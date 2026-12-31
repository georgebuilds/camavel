module Timezone = Schedule_cron.Timezone
module Cron = Schedule_cron.Cron

type overlap_policy = Allow_overlap | Without_overlapping of { lease_s : int }

type action =
  | Inline of (Env.t -> (unit, string) result)
  | Enqueue_job : {
      spec : 'a Camavel_db.Jobs.spec;
      make_payload : now:Ptime.t -> 'a;
    }
      -> action

let is_valid_task_name s =
  let len = String.length s in
  if len < 1 || len > 128 then false
  else
    let is_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
    let is_rest = function
      | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '-' -> true
      | _ -> false
    in
    if not (is_start s.[0]) then false
    else
      let rec loop i =
        if i >= len then true else if is_rest s.[i] then loop (i + 1) else false
      in
      loop 1

let validate_overlap = function
  | Allow_overlap -> ()
  | Without_overlapping { lease_s } ->
      if lease_s < 5 || lease_s > 86_400 then
        invalid_arg
          (Printf.sprintf
             "Camavel.Schedule.Task: lease_s (%d) must be in [5..86400]" lease_s)

module Task = struct
  type t = {
    name : string;
    description : string option;
    schedule : Cron.t;
    timezone : Timezone.t option;
    overlap : overlap_policy;
    timeout_s : float;
    action : action;
  }

  let validate ~name ~overlap ~timeout_s =
    if not (is_valid_task_name name) then
      invalid_arg
        (Printf.sprintf
           "Camavel.Schedule.Task: invalid task name %S (must match \
            ^[a-z0-9][a-z0-9._:-]{0,127}$)"
           name);
    if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
      invalid_arg "Camavel.Schedule.Task: timeout_s must be finite and positive";
    validate_overlap overlap

  let inline ~name ?description ?timezone ?(overlap = Allow_overlap)
      ?(timeout_s = 55.0) ~schedule fn =
    validate ~name ~overlap ~timeout_s;
    {
      name;
      description;
      schedule;
      timezone;
      overlap;
      timeout_s;
      action = Inline fn;
    }

  let job ~name ?description ?timezone ?(overlap = Allow_overlap) ~schedule spec
      make_payload =
    let timeout_s = 55.0 in
    validate ~name ~overlap ~timeout_s;
    {
      name;
      description;
      schedule;
      timezone;
      overlap;
      timeout_s;
      action = Enqueue_job { spec; make_payload };
    }

  let without_overlapping ?(lease_s = 300) task =
    let overlap = Without_overlapping { lease_s } in
    validate_overlap overlap;
    { task with overlap }

  let allow_overlap task = { task with overlap = Allow_overlap }
end

module Registry = struct
  type t = { mutable tasks : Task.t list }

  let create () = { tasks = [] }

  let find reg name =
    List.find_opt (fun (t : Task.t) -> String.equal t.name name) reg.tasks

  let register reg (task : Task.t) =
    match find reg task.name with
    | Some _ -> Error (`Duplicate_task task.name)
    | None ->
        reg.tasks <- reg.tasks @ [ task ];
        Ok ()

  let register_exn reg task =
    match register reg task with
    | Ok () -> ()
    | Error (`Duplicate_task name) ->
        invalid_arg
          (Printf.sprintf "Camavel.Schedule.Registry: duplicate task %S" name)

  let of_list_exn tasks =
    let reg = create () in
    List.iter (register_exn reg) tasks;
    reg

  let list reg = reg.tasks
end

type status =
  | Executed
  | Enqueued of int64
  | Skipped_not_due
  | Skipped_overlapping
  | Failed of string
  | Timed_out of float

type task_outcome = {
  task_name : string;
  slot_utc : Ptime.t;
  status : status;
  duration_ms : float;
}

type tick_report = {
  evaluated_at : Ptime.t;
  slot_utc : Ptime.t;
  owner_id : string;
  due_count : int;
  executed_count : int;
  enqueued_count : int;
  skipped_overlapping_count : int;
  skipped_not_due_count : int;
  failed_count : int;
  outcomes : task_outcome list;
}

let rfc3339_ms pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 pt
let rfc3339_us pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let ptime_of_clock clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some pt -> pt
  | None -> Ptime.epoch

let add_seconds pt secs =
  match Ptime.Span.of_float_s (float_of_int secs) with
  | None -> pt
  | Some sp -> Option.value ~default:pt (Ptime.add_span pt sp)

let pg_advisory_xact_lock_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Schedule.pg_advisory_xact_lock"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->! Caqti_type.bool)
      @@ "SELECT pg_try_advisory_xact_lock(29471, hashtext(?::text))")

let claim_lease_param_type =
  Caqti_type.(t2 (t4 string string string string) (t2 string string))

let claim_lease_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Schedule.claim_lease_pg"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (claim_lease_param_type ->? Caqti_type.string)
      @@ "INSERT INTO scheduler_leases (task_name, owner_id, leased_until, \
          last_run_at, last_status) VALUES (?, ?, ?::text::timestamptz, \
          ?::text::timestamptz, 'running') ON CONFLICT (task_name) DO UPDATE \
          SET owner_id = EXCLUDED.owner_id, leased_until = \
          EXCLUDED.leased_until, last_run_at = EXCLUDED.last_run_at, \
          last_status = 'running' WHERE (scheduler_leases.leased_until IS NULL \
          OR scheduler_leases.leased_until <= ?::text::timestamptz) AND \
          (scheduler_leases.last_run_at IS NULL OR \
          scheduler_leases.last_run_at < ?::text::timestamptz) RETURNING \
          owner_id")

let claim_lease_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Schedule.claim_lease_sqlite"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (claim_lease_param_type ->? Caqti_type.string)
      @@ "INSERT INTO scheduler_leases (task_name, owner_id, leased_until, \
          last_run_at, last_status) VALUES (?, ?, ?, ?, 'running') ON CONFLICT \
          (task_name) DO UPDATE SET owner_id = excluded.owner_id, leased_until \
          = excluded.leased_until, last_run_at = excluded.last_run_at, \
          last_status = 'running' WHERE (scheduler_leases.leased_until IS NULL \
          OR scheduler_leases.leased_until <= ?) AND \
          (scheduler_leases.last_run_at IS NULL OR \
          scheduler_leases.last_run_at < ?) RETURNING owner_id")

let renew_lease_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Schedule.renew_lease_pg"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? Caqti_type.string)
      @@ "UPDATE scheduler_leases SET leased_until = ?::text::timestamptz \
          WHERE task_name = ? AND owner_id = ? AND leased_until IS NOT NULL \
          RETURNING owner_id")

let renew_lease_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Schedule.renew_lease_sqlite"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? Caqti_type.string)
      @@ "UPDATE scheduler_leases SET leased_until = ? WHERE task_name = ? AND \
          owner_id = ? AND leased_until IS NOT NULL RETURNING owner_id")

let complete_lease_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Schedule.complete_lease"
    ~module_path:"packages/camavel/schedule.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "UPDATE scheduler_leases SET leased_until = NULL, last_status = ? \
          WHERE task_name = ? AND owner_id = ?")

let register_queries () = ()

let hex_of_bytes s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let generate_owner_id () =
  Rng_init.ensure ();
  let host = try Unix.gethostname () with Unix.Unix_error _ -> "host" in
  let pid = Unix.getpid () in
  let nonce = hex_of_bytes (Mirage_crypto_rng.generate 8) in
  Printf.sprintf "%s:%d:%s" host pid nonce

let describe_tasks reg ~default_tz ~now =
  Registry.list reg
  |> List.map (fun (task : Task.t) ->
      let tz = Option.value ~default:default_tz task.timezone in
      let kind, job_name, queue =
        match task.action with
        | Inline _ -> ("inline", `Null, `Null)
        | Enqueue_job { spec; _ } ->
            ("job", `String spec.name, `String spec.queue)
      in
      let without_overlapping, lease_seconds =
        match task.overlap with
        | Allow_overlap -> (false, `Null)
        | Without_overlapping { lease_s } -> (true, `Int lease_s)
      in
      let next_due =
        match Cron.next_due_after task.schedule ~tz ~after:now with
        | Some pt -> `String (rfc3339_ms pt)
        | None -> `Null
      in
      `Assoc
        [
          ("name", `String task.name);
          ( "description",
            match task.description with Some d -> `String d | None -> `Null );
          ("cron", `String (Cron.to_canonical_string task.schedule));
          ("timezone", `String (Timezone.name tz));
          ("kind", `String kind);
          ("jobName", job_name);
          ("queue", queue);
          ("withoutOverlapping", `Bool without_overlapping);
          ("leaseSeconds", lease_seconds);
          ("timeoutSeconds", `Float task.timeout_s);
          ("nextDueAt", next_due);
        ])

let claim_overlap_lease (pool : Camavel_db.Pool.t) ~task_name ~owner_id ~now
    ~slot_utc ~lease_s =
  let now_s = rfc3339_us now in
  let slot_s = rfc3339_us slot_utc in
  let leased_until_s = rfc3339_us (add_seconds now lease_s) in
  let res =
    Camavel_db.Tx.transaction pool (fun tx ->
        let is_pg =
          Camavel_db.Dialect.equal (Camavel_db.Tx.dialect tx)
            Camavel_db.Dialect.Postgres
        in
        if is_pg then
          let got_lock =
            Camavel_db.Query.find ~name:"schedule.advisory_lock" tx
              pg_advisory_xact_lock_req task_name
          in
          if not got_lock then Ok false
          else
            match
              Camavel_db.Query.find_opt ~name:"schedule.claim_lease_pg" tx
                claim_lease_pg_req
                ((task_name, owner_id, leased_until_s, slot_s), (now_s, slot_s))
            with
            | Some _ -> Ok true
            | None -> Ok false
        else
          match
            Camavel_db.Query.find_opt ~name:"schedule.claim_lease_sqlite" tx
              claim_lease_sqlite_req
              ((task_name, owner_id, leased_until_s, slot_s), (now_s, slot_s))
          with
          | Some _ -> Ok true
          | None -> Ok false)
  in
  match res with Ok b -> b | Error () -> false

let finish_overlap_lease (pool : Camavel_db.Pool.t) ~task_name ~owner_id
    ~status_str =
  Eio.Cancel.protect (fun () ->
      Camavel_db.Query.On_pool.exec ~name:"schedule.complete_lease" pool
        complete_lease_req
        (status_str, task_name, owner_id))

let status_db_label = function
  | Executed | Enqueued _ -> "succeeded"
  | Timed_out _ -> "timed_out"
  | Failed _ | Skipped_not_due | Skipped_overlapping -> "failed"

let execute_action (env : Env.t) ~(task : Task.t) ~slot_utc =
  match task.action with
  | Inline fn -> (
      try
        match
          Eio.Time.with_timeout env.clock task.timeout_s (fun () -> Ok (fn env))
        with
        | Ok (Ok ()) -> Executed
        | Ok (Error msg) -> Failed msg
        | Error `Timeout -> Timed_out task.timeout_s
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn -> Failed (Printexc.to_string exn))
  | Enqueue_job { spec; make_payload } -> (
      try
        let payload = make_payload ~now:slot_utc in
        match
          Camavel_db.Tx.transaction env.db (fun tx ->
              Ok (Camavel_db.Jobs.enqueue tx spec payload))
        with
        | Ok job_id -> Enqueued job_id
        | Error () -> Failed "Transaction aborted while enqueueing job"
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn -> Failed (Printexc.to_string exn))

let run_single_task (env : Env.t) ~owner_id ~evaluated_at ~slot_utc ~lease_now
    (task : Task.t) =
  let tz = Option.value ~default:env.config.schedule_timezone task.timezone in
  if not (Cron.is_due task.schedule ~tz ~now:evaluated_at) then
    {
      task_name = task.name;
      slot_utc;
      status = Skipped_not_due;
      duration_ms = 0.0;
    }
  else
    let t0 = Unix.gettimeofday () in
    let status =
      match task.overlap with
      | Allow_overlap -> execute_action env ~task ~slot_utc
      | Without_overlapping { lease_s } -> (
          let claimed =
            try
              Ok
                (claim_overlap_lease env.db ~task_name:task.name ~owner_id
                   ~now:(lease_now ()) ~slot_utc ~lease_s)
            with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | _ -> Error ()
          in
          match claimed with
          | Error () -> Failed "Unable to claim scheduler lease"
          | Ok false -> Skipped_overlapping
          | Ok true ->
              let recorded = ref "failed" in
              Fun.protect
                ~finally:(fun () ->
                  try
                    finish_overlap_lease env.db ~task_name:task.name ~owner_id
                      ~status_str:!recorded
                  with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | _ -> ())
                (fun () ->
                  let lease = float_of_int lease_s in
                  (* A renewal that fails is retried while the lease is still
                     held. The task stops shortly before another process could
                     claim the slot. *)
                  let rec renew ~give_up_at ~delay =
                    Eio.Time.sleep env.clock delay;
                    let started = Eio.Time.now env.clock in
                    let expiry =
                      rfc3339_us (add_seconds (lease_now ()) lease_s)
                    in
                    match
                      Eio.Time.with_timeout_exn env.clock
                        (Float.max 0.1 (give_up_at -. started))
                        (fun () ->
                          Camavel_db.Query.On_pool.find_opt
                            ~name:"schedule.renew_lease" env.db
                            (match Camavel_db.Pool.dialect env.db with
                            | Postgres -> renew_lease_pg_req
                            | Sqlite -> renew_lease_sqlite_req)
                            (expiry, task.name, owner_id))
                    with
                    | Some _ ->
                        renew
                          ~give_up_at:(started +. (lease *. 0.9))
                          ~delay:(lease /. 3.)
                    | None -> Failed "Scheduler lease lost"
                    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
                    | exception _ ->
                        let delay = Float.min 5. (lease /. 10.) in
                        if Eio.Time.now env.clock +. delay < give_up_at then
                          renew ~give_up_at ~delay
                        else Failed "Unable to renew scheduler lease"
                  in
                  let st =
                    Eio.Fiber.first
                      (fun () -> execute_action env ~task ~slot_utc)
                      (fun () ->
                        renew
                          ~give_up_at:(Eio.Time.now env.clock +. (lease *. 0.9))
                          ~delay:(lease /. 3.))
                  in
                  recorded := status_db_label st;
                  st))
    in
    let duration_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
    { task_name = task.name; slot_utc; status; duration_ms }

(* [in_flight] holds the [Without_overlapping] tasks that are running or waiting
   for [sem], so later ticks skip them instead of queueing behind them. *)
let run_tick (env : Env.t) reg ~sem ~in_flight ?owner_id ?now ?on_task_outcome
    () =
  let evaluated_at =
    match now with Some pt -> pt | None -> ptime_of_clock env.clock
  in
  let started = ptime_of_clock env.clock in
  let lease_now () =
    let elapsed = Ptime.diff (ptime_of_clock env.clock) started in
    Option.value ~default:evaluated_at (Ptime.add_span evaluated_at elapsed)
  in
  let slot_utc = Cron.minute_slot evaluated_at in
  let owner_id =
    match owner_id with Some id -> id | None -> generate_owner_id ()
  in
  let tasks = Registry.list reg in
  let count = List.length tasks in
  let slots : task_outcome option array = Array.make count None in
  Eio.Switch.run (fun sw ->
      let record idx outcome =
        slots.(idx) <- Some outcome;
        Option.iter (fun cb -> cb outcome) on_task_outcome
      in
      let skip idx (task : Task.t) status =
        record idx
          { task_name = task.name; slot_utc; status; duration_ms = 0.0 }
      in
      List.iteri
        (fun idx (task : Task.t) ->
          let tz =
            Option.value ~default:env.config.schedule_timezone task.timezone
          in
          let exclusive =
            match task.overlap with
            | Allow_overlap -> false
            | Without_overlapping _ -> true
          in
          if not (Cron.is_due task.schedule ~tz ~now:evaluated_at) then
            skip idx task Skipped_not_due
          else if exclusive && Hashtbl.mem in_flight task.name then
            skip idx task Skipped_overlapping
          else (
            if exclusive then Hashtbl.replace in_flight task.name ();
            Eio.Fiber.fork ~sw (fun () ->
                Fun.protect
                  ~finally:(fun () ->
                    if exclusive then Hashtbl.remove in_flight task.name)
                  (fun () ->
                    Eio.Semaphore.acquire sem;
                    Fun.protect
                      ~finally:(fun () -> Eio.Semaphore.release sem)
                      (fun () ->
                        record idx
                          (run_single_task env ~owner_id ~evaluated_at ~slot_utc
                             ~lease_now task))))))
        tasks);
  let outcomes = Array.to_list slots |> List.filter_map (fun x -> x) in
  let due_count = ref 0 in
  let executed_count = ref 0 in
  let enqueued_count = ref 0 in
  let skipped_overlapping_count = ref 0 in
  let skipped_not_due_count = ref 0 in
  let failed_count = ref 0 in
  List.iter
    (fun (o : task_outcome) ->
      match o.status with
      | Executed ->
          incr due_count;
          incr executed_count
      | Enqueued _ ->
          incr due_count;
          incr enqueued_count
      | Skipped_overlapping ->
          incr due_count;
          incr skipped_overlapping_count
      | Skipped_not_due -> incr skipped_not_due_count
      | Failed _ | Timed_out _ ->
          incr due_count;
          incr failed_count)
    outcomes;
  {
    evaluated_at;
    slot_utc;
    owner_id;
    due_count = !due_count;
    executed_count = !executed_count;
    enqueued_count = !enqueued_count;
    skipped_overlapping_count = !skipped_overlapping_count;
    skipped_not_due_count = !skipped_not_due_count;
    failed_count = !failed_count;
    outcomes;
  }

let run_due env reg ?owner_id ?now ?(max_concurrency = 8) ?on_task_outcome () =
  let sem = Eio.Semaphore.make (max 1 max_concurrency) in
  run_tick env reg ~sem ~in_flight:(Hashtbl.create 16) ?owner_id ?now
    ?on_task_outcome ()

let outcome_to_yojson (o : task_outcome) : Yojson.Safe.t =
  let status_s, job_id, error =
    match o.status with
    | Executed -> ("executed", `Null, `Null)
    | Enqueued id -> ("enqueued", `Intlit (Int64.to_string id), `Null)
    | Skipped_not_due -> ("skipped_not_due", `Null, `Null)
    | Skipped_overlapping -> ("skipped_overlapping", `Null, `Null)
    | Failed msg -> ("failed", `Null, `String msg)
    | Timed_out secs ->
        ( "timed_out",
          `Null,
          `String (Printf.sprintf "Task timed out after %.3fs" secs) )
  in
  let duration_rounded = Float.round (o.duration_ms *. 100.0) /. 100.0 in
  `Assoc
    [
      ("taskName", `String o.task_name);
      ("slotUtc", `String (rfc3339_ms o.slot_utc));
      ("status", `String status_s);
      ("jobId", job_id);
      ("durationMs", `Float duration_rounded);
      ("error", error);
    ]

let tick_report_to_yojson (r : tick_report) : Yojson.Safe.t =
  `Assoc
    [
      ("evaluatedAt", `String (rfc3339_ms r.evaluated_at));
      ("slotUtc", `String (rfc3339_ms r.slot_utc));
      ("ownerId", `String r.owner_id);
      ("dueCount", `Int r.due_count);
      ("executedCount", `Int r.executed_count);
      ("enqueuedCount", `Int r.enqueued_count);
      ("skippedOverlappingCount", `Int r.skipped_overlapping_count);
      ("skippedNotDueCount", `Int r.skipped_not_due_count);
      ("failedCount", `Int r.failed_count);
      ("outcomes", `List (List.map outcome_to_yojson r.outcomes));
    ]

exception Drain_timeout_abort

let work ~sw:_ ~shutdown ?owner_id ?(poll_interval_s = 1.0)
    ?(max_concurrency = 8) ?on_tick ?on_task_outcome (env : Env.t) reg =
  let owner_id =
    match owner_id with Some id -> id | None -> generate_owner_id ()
  in
  let poll_interval_s = Float.max 0.01 poll_interval_s in
  (* Ticks run concurrently, so a long task does not delay the other tasks. All
     ticks share one task limit. *)
  let sem = Eio.Semaphore.make (max 1 max_concurrency) in
  let in_flight = Hashtbl.create 16 in
  let running_ticks = ref 0 in
  let tick_finished = Eio.Condition.create () in
  let last_slot : Ptime.t option ref = ref None in
  let rec loop tick_sw =
    if Shutdown.is_draining shutdown then ()
    else
      let now = ptime_of_clock env.clock in
      let cur_slot = Cron.minute_slot now in
      let should_run =
        match !last_slot with
        | None -> true
        | Some prev -> not (Ptime.equal prev cur_slot)
      in
      if should_run then (
        last_slot := Some cur_slot;
        incr running_ticks;
        Eio.Fiber.fork ~sw:tick_sw (fun () ->
            Fun.protect
              ~finally:(fun () ->
                decr running_ticks;
                Eio.Condition.broadcast tick_finished)
              (fun () ->
                let report =
                  run_tick env reg ~sem ~in_flight ~owner_id ~now
                    ?on_task_outcome ()
                in
                Option.iter (fun cb -> cb report) on_tick)));
      if Shutdown.is_draining shutdown then ()
      else (
        Eio.Fiber.first
          (fun () -> Eio.Promise.await (Shutdown.stop_promise shutdown))
          (fun () -> Eio.Time.sleep env.clock poll_interval_s);
        loop tick_sw)
  in
  try
    Eio.Switch.run (fun tick_sw ->
        loop tick_sw;
        let rec await_ticks () =
          if !running_ticks > 0 then (
            Eio.Condition.await_no_mutex tick_finished;
            await_ticks ())
        in
        match
          Eio.Time.with_timeout env.clock (Shutdown.drain_timeout_s shutdown)
            (fun () -> Ok (await_ticks ()))
        with
        | Ok () -> ()
        | Error `Timeout -> Eio.Switch.fail tick_sw Drain_timeout_abort)
  with Drain_timeout_abort -> ()
