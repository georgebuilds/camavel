type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
  contract : 'a Shared.Contract.t;
  max_attempts : int;
  lease_s : float;
  backoff : backoff;
  handler : Db.Pool.t -> 'a -> (unit, string) result;
}

type job_record = {
  id : Shared.Ids.Job_id.t;
  queue : string;
  job_name : string;
  payload_version : int;
  payload_json : string;
  attempts : int;
  max_attempts : int;
  available_at : Ptime.t;
  leased_until : Ptime.t option;
  leased_by : string option;
  created_at : Ptime.t;
}

type worker_config = {
  worker_id : string;
  queues : string list;
  concurrency : int;
  poll_interval_s : float;
  heartbeat_interval_s : float;
  drain_timeout_s : float;
  max_jobs : int option;
  enable_pg_listen : bool;
}

type worker_summary = {
  claimed : int;
  succeeded : int;
  retried : int;
  failed_terminal : int;
  listen_wakeups : int;
  poll_wakeups : int;
}

module Registry = struct
  type packed = Packed : 'a spec -> packed
  type t = (string, packed) Hashtbl.t

  let create () = Hashtbl.create 16
  let register tbl spec = Hashtbl.replace tbl spec.name (Packed spec)
  let has tbl name = Hashtbl.mem tbl name
  let find_opt tbl name = Hashtbl.find_opt tbl name
end

let job_id_of_int64 n =
  match Shared.Ids.Job_id.of_string (Int64.to_string n) with
  | Ok id -> id
  | Error msg -> failwith ("Jobs.job_id_of_int64: " ^ msg)

let int64_of_job_id jid =
  match Int64.of_string_opt (Shared.Ids.Job_id.to_string jid) with
  | Some n -> n
  | None -> invalid_arg ("Jobs: non-integer Job_id: " ^ Shared.Ids.Job_id.to_string jid)

let rfc3339_ms t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t

let parse_sqlite_ts s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> t
      | Error _ -> Ptime.epoch)

let add_seconds t secs =
  match Ptime.Span.of_float_s (max 0.0 secs) with
  | None -> t
  | Some span -> Option.value (Ptime.add_span t span) ~default:t

let insert_job_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Jobs.insert_job_pg"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string int32 string int32 (option ptime))
      ->! Caqti_type.int64
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, max_attempts, available_at) \
          VALUES (?, ?, ?, ?::jsonb, ?, COALESCE(?, now())) RETURNING id")

let insert_job_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Jobs.insert_job_sqlite"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string int32 string int32 (option string))
      ->! Caqti_type.int64
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, max_attempts, available_at) \
          VALUES (?, ?, ?, ?, ?, COALESCE(?, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))) RETURNING id")

let pg_job_row_type =
  let open Caqti_type in
  t2
    (t6 int64 string string int32 string int32)
    (t5 int32 ptime (option ptime) (option string) ptime)

let sqlite_job_row_type =
  let open Caqti_type in
  t2
    (t6 int64 string string int32 string int32)
    (t5 int32 string (option string) (option string) string)

let claim_next_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Jobs.claim_next_pg"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t3 string float string) ->? pg_job_row_type
      @@ "WITH candidate AS ( \
            SELECT id FROM jobs \
            WHERE queue = ANY(string_to_array(?, ',')) \
              AND available_at <= now() \
              AND (leased_until IS NULL OR leased_until <= now()) \
            ORDER BY available_at ASC, id ASC \
            FOR UPDATE SKIP LOCKED \
            LIMIT 1 \
          ) \
          UPDATE jobs AS j \
          SET attempts = j.attempts + 1, \
              leased_until = now() + (? * interval '1 second'), \
              leased_by = ? \
          FROM candidate \
          WHERE j.id = candidate.id \
          RETURNING j.id, j.queue, j.job_name, j.payload_version, j.payload::text, \
                    j.attempts, j.max_attempts, j.available_at, j.leased_until, \
                    j.leased_by, j.created_at")

let claim_next_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Jobs.claim_next_sqlite"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string string string string string) ->? sqlite_job_row_type
      @@ "UPDATE jobs \
          SET attempts = attempts + 1, \
              leased_until = ?, \
              leased_by = ? \
          WHERE id = ( \
            SELECT id FROM jobs \
            WHERE instr(',' || ? || ',', ',' || queue || ',') > 0 \
              AND available_at <= ? \
              AND (leased_until IS NULL OR leased_until <= ?) \
            ORDER BY available_at ASC, id ASC \
            LIMIT 1 \
          ) \
          RETURNING id, queue, job_name, payload_version, payload, \
                    attempts, max_attempts, available_at, leased_until, \
                    leased_by, created_at")

let renew_lease_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Jobs.renew_lease_pg"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t3 float int64 string) ->? Caqti_type.int64
      @@ "UPDATE jobs \
          SET leased_until = now() + (? * interval '1 second') \
          WHERE id = ? AND leased_by = ? \
          RETURNING id")

let renew_lease_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Jobs.renew_lease_sqlite"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t3 string int64 string) ->? Caqti_type.int64
      @@ "UPDATE jobs \
          SET leased_until = ? \
          WHERE id = ? AND leased_by = ? \
          RETURNING id")

let complete_job_req =
  Db.Query_registry.register
    ~dialects:`Both
    ~name:"App.Framework.Jobs.complete_job"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t2 int64 string) ->. Caqti_type.unit
      @@ "DELETE FROM jobs WHERE id = ? AND leased_by = ?")

let reschedule_job_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Jobs.reschedule_job_pg"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t2 float int64) ->. Caqti_type.unit
      @@ "UPDATE jobs \
          SET available_at = now() + (? * interval '1 second'), \
              leased_until = NULL, \
              leased_by = NULL \
          WHERE id = ?")

let reschedule_job_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Jobs.reschedule_job_sqlite"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t2 string int64) ->. Caqti_type.unit
      @@ "UPDATE jobs \
          SET available_at = ?, \
              leased_until = NULL, \
              leased_by = NULL \
          WHERE id = ?")

let archive_failed_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Jobs.archive_failed_pg"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 int64 string string int32 string string) ->. Caqti_type.unit
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, payload_version, payload, last_error) \
          VALUES (?, ?, ?, ?, ?::jsonb, ?) \
          ON CONFLICT (original_job_id) DO NOTHING")

let archive_failed_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Jobs.archive_failed_sqlite"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 int64 string string int32 string string) ->. Caqti_type.unit
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, payload_version, payload, last_error) \
          VALUES (?, ?, ?, ?, ?, ?) \
          ON CONFLICT (original_job_id) DO NOTHING")

let delete_job_by_id_req =
  Db.Query_registry.register
    ~dialects:`Both
    ~name:"App.Framework.Jobs.delete_job_by_id"
    ~module_path:"app/framework/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.int64 ->. Caqti_type.unit
      @@ "DELETE FROM jobs WHERE id = ?")

let enqueue ?available_at tx spec payload =
  let payload_json =
    Contract_yojson.encode spec.contract payload |> Yojson.Safe.to_string
  in
  let raw_id =
    match Db.Tx.dialect tx with
    | Db.Postgres ->
        Db.find ~name:"Jobs.insert_job_pg" tx insert_job_pg_req
          ( spec.queue,
            spec.name,
            Int32.of_int spec.payload_version,
            payload_json,
            Int32.of_int spec.max_attempts,
            available_at )
    | Db.Sqlite ->
        Db.find ~name:"Jobs.insert_job_sqlite" tx insert_job_sqlite_req
          ( spec.queue,
            spec.name,
            Int32.of_int spec.payload_version,
            payload_json,
            Int32.of_int spec.max_attempts,
            Option.map rfc3339_ms available_at )
  in
  Db.notify tx ~channel:"laravel_ml_jobs" ~payload:spec.queue;
  job_id_of_int64 raw_id

let record_of_pg_row
    ( (id, queue, job_name, payload_version, payload_json, attempts),
      (max_attempts, available_at, leased_until, leased_by, created_at) ) =
  {
    id = job_id_of_int64 id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    available_at;
    leased_until;
    leased_by;
    created_at;
  }

let record_of_sqlite_row
    ( (id, queue, job_name, payload_version, payload_json, attempts),
      (max_attempts, available_at, leased_until, leased_by, created_at) ) =
  {
    id = job_id_of_int64 id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    available_at = parse_sqlite_ts available_at;
    leased_until = Option.map parse_sqlite_ts leased_until;
    leased_by;
    created_at = parse_sqlite_ts created_at;
  }

let claim_next pool ~worker_id ~queues ~lease_s =
  if queues = [] then
    None
  else
    let queues_csv = String.concat "," queues in
    let res =
      match Db.Pool.dialect pool with
      | Db.Postgres ->
          Db.transaction pool (fun tx ->
            let row =
              Db.find_opt ~name:"Jobs.claim_next_pg" tx claim_next_pg_req
                (queues_csv, lease_s, worker_id)
            in
            Ok (Option.map record_of_pg_row row))
      | Db.Sqlite ->
          let now = Ptime_clock.now () in
          let now_s = rfc3339_ms now in
          let lease_s_iso = rfc3339_ms (add_seconds now lease_s) in
          Db.transaction ~sqlite_mode:`Immediate pool (fun tx ->
            let row =
              Db.find_opt ~name:"Jobs.claim_next_sqlite" tx claim_next_sqlite_req
                (lease_s_iso, worker_id, queues_csv, now_s, now_s)
            in
            Ok (Option.map record_of_sqlite_row row))
    in
    match res with
    | Ok opt -> opt
    | Error _ -> None

let renew_lease pool ~job_id ~worker_id ~lease_s =
  let raw_id = int64_of_job_id job_id in
  match Db.Pool.dialect pool with
  | Db.Postgres ->
      Option.is_some
        (Db.query_find_opt ~name:"Jobs.renew_lease_pg" pool renew_lease_pg_req
           (lease_s, raw_id, worker_id))
  | Db.Sqlite ->
      let lease_iso = rfc3339_ms (add_seconds (Ptime_clock.now ()) lease_s) in
      Option.is_some
        (Db.query_find_opt ~name:"Jobs.renew_lease_sqlite" pool
           renew_lease_sqlite_req (lease_iso, raw_id, worker_id))

let compute_backoff backoff ~attempts =
  match backoff with
  | Fixed s -> max 0.0 s
  | Exponential { base_s; max_s; jitter } ->
      let exp = float_of_int (max 0 (attempts - 1)) in
      let raw = min max_s (base_s *. (2.0 ** exp)) in
      if jitter then raw *. (0.75 +. Random.float 0.25) else raw

let finish_success pool ~job_id ~worker_id =
  let raw_id = int64_of_job_id job_id in
  Db.query_exec ~name:"Jobs.complete_job" pool complete_job_req (raw_id, worker_id)

let finish_failure pool (job : job_record) ~backoff ~last_error =
  let raw_id = int64_of_job_id job.id in
  if job.attempts < job.max_attempts then (
    let delay_s = compute_backoff backoff ~attempts:job.attempts in
    (match Db.Pool.dialect pool with
     | Db.Postgres ->
         Db.query_exec ~name:"Jobs.reschedule_job_pg" pool reschedule_job_pg_req
           (delay_s, raw_id)
     | Db.Sqlite ->
         let next_iso = rfc3339_ms (add_seconds (Ptime_clock.now ()) delay_s) in
         Db.query_exec ~name:"Jobs.reschedule_job_sqlite" pool
           reschedule_job_sqlite_req (next_iso, raw_id));
    `Retried)
  else (
    ignore
      (Db.transaction pool (fun tx ->
         (match Db.Tx.dialect tx with
          | Db.Postgres ->
              Db.exec ~name:"Jobs.archive_failed_pg" tx archive_failed_pg_req
                ( raw_id,
                  job.queue,
                  job.job_name,
                  Int32.of_int job.payload_version,
                  job.payload_json,
                  last_error )
          | Db.Sqlite ->
              Db.exec ~name:"Jobs.archive_failed_sqlite" tx archive_failed_sqlite_req
                ( raw_id,
                  job.queue,
                  job.job_name,
                  Int32.of_int job.payload_version,
                  job.payload_json,
                  last_error ));
         Db.exec ~name:"Jobs.delete_job_by_id" tx delete_job_by_id_req raw_id;
         Ok ()));
    `Failed_terminal)

let format_decode_errors (errs : Contract_yojson.decode_error list) =
  errs
  |> List.map (fun (e : Contract_yojson.decode_error) ->
       let p = String.concat "." e.path in
       if p = "" then e.message else p ^ ": " ^ e.message)
  |> String.concat "; "

let execute_claimed_job ~clock ~pool ~registry ~(config : worker_config)
    (job : job_record) =
  match Registry.find_opt registry job.job_name with
  | None ->
      finish_failure pool job ~backoff:(Fixed 1.0)
        ~last_error:("Unregistered job: " ^ job.job_name)
  | Some (Registry.Packed spec) -> (
      let decoded_res =
        try
          let json = Yojson.Safe.from_string job.payload_json in
          Contract_yojson.decode spec.contract json
          |> Result.map_error format_decode_errors
        with Yojson.Json_error msg -> Error ("Invalid job JSON: " ^ msg)
      in
      match decoded_res with
      | Error msg ->
          finish_failure pool job ~backoff:spec.backoff ~last_error:msg
      | Ok payload -> (
          let hb_stop = Atomic.make false in
          let hb_cond = Eio.Condition.create () in
          let handler_res =
            Eio.Switch.run (fun job_sw ->
              Eio.Fiber.fork ~sw:job_sw (fun () ->
                let rec hb_loop () =
                  if not (Atomic.get hb_stop) then (
                    ignore
                      (Eio.Time.with_timeout clock config.heartbeat_interval_s
                         (fun () ->
                           Eio.Condition.await_no_mutex hb_cond;
                           Ok ()));
                    if not (Atomic.get hb_stop) then (
                      (try
                         ignore
                           (renew_lease pool ~job_id:job.id
                              ~worker_id:config.worker_id ~lease_s:spec.lease_s)
                       with _ -> ());
                      hb_loop ()))
                in
                hb_loop ());
              Fun.protect
                ~finally:(fun () ->
                  Atomic.set hb_stop true;
                  Eio.Condition.broadcast hb_cond)
                (fun () ->
                  try spec.handler pool payload
                  with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | exn -> Error ("Unhandled exception: " ^ Printexc.to_string exn)))
          in
          match handler_res with
          | Ok () ->
              finish_success pool ~job_id:job.id ~worker_id:config.worker_id;
              `Succeeded
          | Error err_msg ->
              finish_failure pool job ~backoff:spec.backoff ~last_error:err_msg))

let run_pg_listener ~clock ~conninfo ~queues ~stop_flag ~wake_cond
    ~listen_wakeups ~ready_resolver () =
  let ready_signaled = ref false in
  let signal_ready () =
    if not !ready_signaled then (
      ready_signaled := true;
      Eio.Promise.resolve ready_resolver ())
  in
  let rec connect_loop backoff_s =
    if not (Atomic.get stop_flag) then (
      let conn_opt =
        try
          let c = new Postgresql.connection ~conninfo () in
          if c#status = Postgresql.Ok then (
            ignore
              (c#exec ~expect:[ Postgresql.Command_ok ]
                 "LISTEN laravel_ml_jobs");
            Some c)
          else (
            c#finish;
            None)
        with _ -> None
      in
      match conn_opt with
      | None ->
          signal_ready ();
          if not (Atomic.get stop_flag) then (
            Eio.Time.sleep clock backoff_s;
            connect_loop (min 5.0 (backoff_s *. 2.0)))
      | Some conn ->
          signal_ready ();
          (* Trigger immediate catch-up poll after connecting / reconnecting. *)
          Eio.Condition.broadcast wake_cond;
          let closed = ref false in
          let finish_conn () =
            if not !closed then (
              closed := true;
              Eio.Cancel.protect (fun () ->
                try conn#finish with _ -> ()))
          in
          let rec drain_notifies matched =
            match conn#notifies with
            | None -> matched
            | Some notif ->
                let extra = notif.Postgresql.Notification.extra in
                let relevant =
                  extra = "" || queues = [] || List.mem extra queues
                in
                drain_notifies (matched || relevant)
          in
          let rec read_loop () =
            if not (Atomic.get stop_flag) then (
              if drain_notifies false then (
                Atomic.incr listen_wakeups;
                Eio.Condition.broadcast wake_cond);
              Eio_unix.await_readable conn#socket_descr;
              if not (Atomic.get stop_flag) then (
                conn#consume_input;
                if drain_notifies false then (
                  Atomic.incr listen_wakeups;
                  Eio.Condition.broadcast wake_cond);
                read_loop ()))
          in
          (match Fun.protect ~finally:finish_conn read_loop with
           | () -> ()
           | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
           | exception _ ->
               if not (Atomic.get stop_flag) then (
                 Eio.Time.sleep clock 0.25;
                 connect_loop 0.5)))
  in
  connect_loop 0.25

let default_lease_for_registry (registry : Registry.t) =
  let found = ref None in
  Hashtbl.iter
    (fun _ (Registry.Packed s) ->
      if !found = None then found := Some s.lease_s)
    registry;
  Option.value !found ~default:30.0

let run_worker ~sw:_ ~clock ~pool ~listen_uri ~registry ~(config : worker_config) =
  let stop_flag = Atomic.make false in
  let wake_cond = Eio.Condition.create () in
  let budget_mu = Eio.Mutex.create () in
  let claimed_or_inflight = ref 0 in
  let claimed = Atomic.make 0 in
  let succeeded = Atomic.make 0 in
  let retried = Atomic.make 0 in
  let failed_terminal = Atomic.make 0 in
  let listen_wakeups = Atomic.make 0 in
  let poll_wakeups = Atomic.make 0 in
  let claim_lease_s = default_lease_for_registry registry in

  let try_claim () =
    let allowed =
      Eio.Mutex.use_rw ~protect:true budget_mu (fun () ->
        match config.max_jobs with
        | None ->
            incr claimed_or_inflight;
            true
        | Some cap ->
            if !claimed_or_inflight >= cap then (
              Atomic.set stop_flag true;
              Eio.Condition.broadcast wake_cond;
              false)
            else (
              incr claimed_or_inflight;
              true))
    in
    if not allowed then
      None
    else (
      match
        claim_next pool ~worker_id:config.worker_id ~queues:config.queues
          ~lease_s:claim_lease_s
      with
      | Some job ->
          let n = Atomic.fetch_and_add claimed 1 + 1 in
          (match config.max_jobs with
           | Some cap when n >= cap ->
               Atomic.set stop_flag true;
               Eio.Condition.broadcast wake_cond
           | _ -> ());
          Some job
      | None ->
          Eio.Mutex.use_rw ~protect:true budget_mu (fun () ->
            decr claimed_or_inflight);
          None)
  in

  (match config.max_jobs with
   | Some cap when cap <= 0 -> Atomic.set stop_flag true
   | _ -> ());

  if not (Atomic.get stop_flag) then
    Eio.Switch.run (fun outer_sw ->
      let bg_sw_ref : Eio.Switch.t option ref = ref None in
      let listen_ready, resolve_listen_ready = Eio.Promise.create () in
      Eio.Fiber.fork ~sw:outer_sw (fun () ->
        try
          Eio.Switch.run (fun bg_sw ->
            bg_sw_ref := Some bg_sw;
            (match config.enable_pg_listen, Db.Pool.dialect pool, listen_uri with
             | true, Db.Postgres, Some uri ->
                 let conninfo = Uri.to_string uri in
                 Eio.Fiber.fork ~sw:bg_sw
                   (run_pg_listener ~clock ~conninfo ~queues:config.queues
                      ~stop_flag ~wake_cond ~listen_wakeups
                      ~ready_resolver:resolve_listen_ready)
             | _ -> Eio.Promise.resolve resolve_listen_ready ());
            Eio.Fiber.fork ~sw:bg_sw (fun () ->
              let rec poll_loop () =
                if not (Atomic.get stop_flag) then (
                  Eio.Time.sleep clock config.poll_interval_s;
                  if not (Atomic.get stop_flag) then (
                    Atomic.incr poll_wakeups;
                    Eio.Condition.broadcast wake_cond;
                    poll_loop ()))
              in
              poll_loop ());
            let rec wait_stop () =
              if not (Atomic.get stop_flag) then (
                Eio.Condition.await_no_mutex wake_cond;
                wait_stop ())
            in
            wait_stop ())
        with Exit -> ());

      Eio.Promise.await listen_ready;

      Eio.Switch.run (fun workers_sw ->
        for _ = 1 to max 1 config.concurrency do
          Eio.Fiber.fork ~sw:workers_sw (fun () ->
            let rec worker_loop () =
              if not (Atomic.get stop_flag) then (
                match try_claim () with
                | Some job ->
                    (match
                       execute_claimed_job ~clock ~pool ~registry ~config job
                     with
                     | `Succeeded -> Atomic.incr succeeded
                     | `Retried -> Atomic.incr retried
                     | `Failed_terminal -> Atomic.incr failed_terminal);
                    worker_loop ()
                | None ->
                    if not (Atomic.get stop_flag) then (
                      Eio.Condition.await_no_mutex wake_cond;
                      worker_loop ()))
            in
            worker_loop ())
        done);
      Atomic.set stop_flag true;
      Eio.Condition.broadcast wake_cond;
      match !bg_sw_ref with
      | Some bg_sw -> (try Eio.Switch.fail bg_sw Exit with _ -> ())
      | None -> ());

  {
    claimed = Atomic.get claimed;
    succeeded = Atomic.get succeeded;
    retried = Atomic.get retried;
    failed_terminal = Atomic.get failed_terminal;
    listen_wakeups = Atomic.get listen_wakeups;
    poll_wakeups = Atomic.get poll_wakeups;
  }
