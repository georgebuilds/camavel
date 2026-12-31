type stop_reason =
  | Once_completed
  | Max_jobs_reached
  | Shutdown_signal
  | Stop_requested

type job_outcome =
  | Succeeded
  | Retried of { delay_s : float; error : string }
  | Archived_exhausted of { failed_job_id : int64 option; error : string }
  | Archived_poison of { failed_job_id : int64 option; error : string }
  | Lease_lost
  | Released_on_shutdown

type job_event = {
  worker_id : string;
  job_id : int64;
  queue : string;
  job_name : string;
  attempt : int;
  max_attempts : int;
  payload_version : int;
  duration_ms : float;
  outcome : job_outcome;
}

type summary = {
  worker_id : string;
  dialect : Dialect.t;
  queues : string list;
  concurrency : int;
  once : bool;
  listen_enabled : bool;
  stop_reason : stop_reason;
  drained_cleanly : bool;
  claimed : int;
  succeeded : int;
  retried : int;
  failed_archived : int;
  poison_archived : int;
  lease_renewals : int;
  released_on_shutdown : int;
  listen_wakeups : int;
  listen_reconnects : int;
  poll_wakeups : int;
  elapsed_ms : float;
}

type unknown_job_policy = Archive_immediately | Retry_until_max_attempts

type config = {
  worker_id : string;
  queues : string list;
  concurrency : int;
  once : bool;
  max_jobs : int option;
  poll_interval_s : float;
  default_lease_s : float;
  drain_timeout_s : float;
  enable_pg_listen : bool;
  listen_uri : Uri.t option;
  unknown_job_policy : unknown_job_policy;
  around_handler :
    (Jobs.job_record ->
    (unit -> (unit, string) result) ->
    (unit, string) result)
    option;
  on_job_event : (job_event -> unit) option;
  on_ready : (unit -> unit) option;
}

let worker_seq = Atomic.make 0

let default_worker_id () =
  let host = try Unix.gethostname () with _ -> "worker" in
  let clean_host =
    String.map
      (fun c ->
        match c with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> Char.lowercase_ascii c
        | _ -> '-')
      host
  in
  let seq = Atomic.fetch_and_add worker_seq 1 + 1 in
  let rnd = Random.bits () land 0xffff in
  Printf.sprintf "%s-%d-%d-%04x" clean_host (Unix.getpid ()) seq rnd

let default_config ?worker_id ?(queues = [ "default"; "mail" ])
    ?(concurrency = 4) ?(once = false) ?max_jobs ?poll_interval_s
    ?(default_lease_s = 30.0) ?(drain_timeout_s = 10.0) ?enable_pg_listen
    ?listen_uri ?(unknown_job_policy = Archive_immediately) ?around_handler
    ?on_job_event ?on_ready dialect =
  let worker_id =
    match worker_id with
    | Some s when String.length (String.trim s) > 0 -> String.trim s
    | _ -> default_worker_id ()
  in
  let poll_interval_s =
    match poll_interval_s with
    | Some v -> v
    | None -> (
        match dialect with Dialect.Postgres -> 1.0 | Dialect.Sqlite -> 0.25)
  in
  let enable_pg_listen =
    match enable_pg_listen with
    | Some b -> b
    | None -> dialect = Dialect.Postgres
  in
  {
    worker_id;
    queues;
    concurrency;
    once;
    max_jobs;
    poll_interval_s;
    default_lease_s;
    drain_timeout_s;
    enable_pg_listen;
    listen_uri;
    unknown_job_policy;
    around_handler;
    on_job_event;
    on_ready;
  }

let stop_reason_to_string = function
  | Once_completed -> "once_completed"
  | Max_jobs_reached -> "max_jobs_reached"
  | Shutdown_signal -> "shutdown_signal"
  | Stop_requested -> "stop_requested"

let summary_to_yojson (s : summary) : Yojson.Safe.t =
  `Assoc
    [
      ("workerId", `String s.worker_id);
      ("dialect", `String (Dialect.to_string s.dialect));
      ("queues", `List (List.map (fun q -> `String q) s.queues));
      ("concurrency", `Int s.concurrency);
      ("once", `Bool s.once);
      ("listenEnabled", `Bool s.listen_enabled);
      ("stopReason", `String (stop_reason_to_string s.stop_reason));
      ("drainedCleanly", `Bool s.drained_cleanly);
      ("claimed", `Int s.claimed);
      ("succeeded", `Int s.succeeded);
      ("retried", `Int s.retried);
      ("failedArchived", `Int s.failed_archived);
      ("poisonArchived", `Int s.poison_archived);
      ("leaseRenewals", `Int s.lease_renewals);
      ("releasedOnShutdown", `Int s.released_on_shutdown);
      ("listenWakeups", `Int s.listen_wakeups);
      ("listenReconnects", `Int s.listen_reconnects);
      ("pollWakeups", `Int s.poll_wakeups);
      ("elapsedMs", `Float s.elapsed_ms);
    ]

exception Lease_lost_exn
exception Drain_timeout_exn

let validate_config (cfg : config) =
  if String.length (String.trim cfg.worker_id) = 0 then
    invalid_arg "Camavel_db.Worker: worker_id must not be empty";
  if cfg.queues = [] then
    invalid_arg "Camavel_db.Worker: queues must not be empty";
  List.iter Jobs.validate_queue_name cfg.queues;
  if cfg.concurrency < 1 then
    invalid_arg
      (Printf.sprintf "Camavel_db.Worker: concurrency must be >= 1 (got %d)"
         cfg.concurrency);
  (match cfg.max_jobs with
  | Some n when n < 1 ->
      invalid_arg
        (Printf.sprintf "Camavel_db.Worker: max_jobs must be >= 1 (got %d)" n)
  | _ -> ());
  if (not (Float.is_finite cfg.poll_interval_s)) || cfg.poll_interval_s <= 0.0
  then invalid_arg "Camavel_db.Worker: poll_interval_s must be > 0.0";
  if (not (Float.is_finite cfg.default_lease_s)) || cfg.default_lease_s <= 0.0
  then invalid_arg "Camavel_db.Worker: default_lease_s must be > 0.0";
  if (not (Float.is_finite cfg.drain_timeout_s)) || cfg.drain_timeout_s <= 0.0
  then invalid_arg "Camavel_db.Worker: drain_timeout_s must be > 0.0"

type wakeup_hook =
  sw:Eio.Switch.t ->
  queues:string list ->
  stop:unit Eio.Promise.t ->
  on_wakeup:(unit -> unit) ->
  on_ready:(unit -> unit) ->
  unit

let run ~sw ~clock ?stop ?wakeup_hook ~pool ~registry ~(config : config) () =
  validate_config config;
  Eio.Switch.check sw;
  let started_at = Eio.Time.now clock in
  let dialect = Pool.dialect pool in
  let effective_max_jobs = if config.once then Some 1 else config.max_jobs in
  let eff_concurrency =
    match effective_max_jobs with
    | Some n -> min config.concurrency n
    | None -> config.concurrency
  in
  let listen_enabled =
    (not config.once) && config.enable_pg_listen && dialect = Dialect.Postgres
  in

  let mu = Eio.Mutex.create () in
  let wakeup_cond = Eio.Condition.create () in
  let wakeup_gen = ref 0 in
  let reserved_claims = ref 0 in
  let stopping = Atomic.make false in
  let drained_cleanly = Atomic.make true in
  let stop_reason_ref : stop_reason option Atomic.t = Atomic.make None in

  let claimed = Atomic.make 0 in
  let succeeded = Atomic.make 0 in
  let retried = Atomic.make 0 in
  let failed_archived = Atomic.make 0 in
  let poison_archived = Atomic.make 0 in
  let lease_renewals = Atomic.make 0 in
  let released_on_shutdown = Atomic.make 0 in
  let poll_wakeups = Atomic.make 0 in

  let bg_stop_p, bg_stop_u = Eio.Promise.create () in
  let bg_stop_resolved = Atomic.make false in
  let stop_background () =
    if Atomic.compare_and_set bg_stop_resolved false true then
      Eio.Promise.resolve bg_stop_u ()
  in
  let signal_wakeup () =
    Eio.Mutex.use_rw ~protect:true mu (fun () ->
        incr wakeup_gen;
        Eio.Condition.broadcast wakeup_cond)
  in
  let request_stop reason =
    ignore (Atomic.compare_and_set stop_reason_ref None (Some reason));
    Atomic.set stopping true;
    stop_background ();
    signal_wakeup ()
  in

  let emit_event (record : Jobs.job_record) ~started_s outcome =
    match config.on_job_event with
    | None -> ()
    | Some cb -> (
        let duration_ms =
          Float.max 0.0 ((Eio.Time.now clock -. started_s) *. 1000.0)
        in
        let ev : job_event =
          {
            worker_id = config.worker_id;
            job_id = record.id;
            queue = record.queue;
            job_name = record.job_name;
            attempt = record.attempts;
            max_attempts = record.max_attempts;
            payload_version = record.payload_version;
            duration_ms;
            outcome;
          }
        in
        try cb ev with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())
  in

  let claim_ids = Random.State.make_self_init () in
  let next_owner () =
    Printf.sprintf "%s:%016Lx%016Lx" config.worker_id
      (Random.State.bits64 claim_ids)
      (Random.State.bits64 claim_ids)
  in
  let owner (record : Jobs.job_record) = Option.get record.leased_by in
  let handle_failure_outcome (record : Jobs.job_record) ~started_s ~backoff
      ~error_msg =
    if record.attempts < record.max_attempts then
      let delay_s = Jobs.compute_backoff_s backoff ~attempt:record.attempts in
      if
        Jobs.reschedule_retry pool ~job_id:record.id ~worker_id:(owner record)
          ~delay_s
      then (
        Atomic.incr retried;
        emit_event record ~started_s (Retried { delay_s; error = error_msg }))
      else emit_event record ~started_s Lease_lost
    else
      match
        Jobs.archive_failed pool ~job_id:record.id ~worker_id:(owner record)
          ~last_error:error_msg
      with
      | Some fid ->
          Atomic.incr failed_archived;
          emit_event record ~started_s
            (Archived_exhausted { failed_job_id = Some fid; error = error_msg })
      | None -> emit_event record ~started_s Lease_lost
  in

  let execute_spec (type a) (spec : a Jobs.spec) (record : Jobs.job_record)
      ~started_s =
    match
      Jobs.decode_payload spec ~stored_version:record.payload_version
        ~payload_json:record.payload_json
    with
    | Error failure -> (
        let msg = Jobs.decode_failure_to_string failure in
        match
          Jobs.archive_failed pool ~job_id:record.id ~worker_id:(owner record)
            ~last_error:msg
        with
        | Some fid ->
            Atomic.incr poison_archived;
            emit_event record ~started_s
              (Archived_poison { failed_job_id = Some fid; error = msg })
        | None -> emit_event record ~started_s Lease_lost)
    | Ok typed_payload -> (
        (* Align leased_until with spec.lease_s when it differs from
           default_lease_s so short-lease jobs expire promptly on crash. *)
        let aligned_ok =
          if Float.abs (spec.lease_s -. config.default_lease_s) > 0.001 then
            Jobs.renew_lease pool ~job_id:record.id ~worker_id:(owner record)
              ~lease_s:spec.lease_s
          else true
        in
        if not aligned_ok then emit_event record ~started_s Lease_lost
        else
          let lease_lost = Atomic.make false in
          let handler_done = Atomic.make false in
          let run_handler_result () =
            Eio.Switch.run (fun job_sw ->
                let hb_interval = Float.max 0.01 (spec.lease_s /. 3.0) in
                Eio.Fiber.fork_daemon ~sw:job_sw (fun () ->
                    let rec hb_loop () =
                      Eio.Time.sleep clock hb_interval;
                      if Atomic.get handler_done then `Stop_daemon
                      else
                        let renewed =
                          try
                            Some
                              (Jobs.renew_lease pool ~job_id:record.id
                                 ~worker_id:(owner record) ~lease_s:spec.lease_s)
                          with
                          | Eio.Cancel.Cancelled _ as exn -> raise exn
                          | _ -> None
                        in
                        match renewed with
                        | Some true ->
                            Atomic.incr lease_renewals;
                            hb_loop ()
                        | Some false ->
                            Atomic.set lease_lost true;
                            Eio.Switch.fail job_sw Lease_lost_exn;
                            `Stop_daemon
                        | None ->
                            if Pool.is_draining pool then `Stop_daemon
                            else hb_loop ()
                    in
                    hb_loop ());
                let invoke () =
                  match config.around_handler with
                  | None -> spec.handler pool typed_payload
                  | Some wrap ->
                      wrap record (fun () -> spec.handler pool typed_payload)
                in
                try
                  let res =
                    Jobs.with_deferral (fun () ->
                        Jobs.with_job_id record.id invoke)
                  in
                  Atomic.set handler_done true;
                  res
                with
                | Eio.Cancel.Cancelled _ as exn -> raise exn
                | exn ->
                    Atomic.set handler_done true;
                    ( Error ("uncaught exception: " ^ Printexc.to_string exn),
                      None ))
          in
          match run_handler_result () with
          | exception Lease_lost_exn -> emit_event record ~started_s Lease_lost
          | exception (Eio.Cancel.Cancelled _ as exn) ->
              if not (Atomic.get lease_lost) then
                Eio.Cancel.protect (fun () ->
                    try
                      if
                        Jobs.release_lease pool ~job_id:record.id
                          ~worker_id:(owner record) ~decrement_attempt:true
                      then (
                        Atomic.incr released_on_shutdown;
                        emit_event record ~started_s Released_on_shutdown)
                      else emit_event record ~started_s Lease_lost
                    with
                    | Eio.Cancel.Cancelled _ as c -> raise c
                    | _ -> ())
              else emit_event record ~started_s Lease_lost;
              raise exn
          | res -> (
              if Atomic.get lease_lost then
                emit_event record ~started_s Lease_lost
              else
                match res with
                | Ok (), Some delay_s ->
                    if
                      Jobs.defer pool ~job_id:record.id
                        ~worker_id:(owner record) ~delay_s
                    then (
                      Atomic.incr retried;
                      emit_event record ~started_s
                        (Retried { delay_s; error = "Job deferred" }))
                    else emit_event record ~started_s Lease_lost
                | Ok (), None ->
                    if
                      Jobs.complete pool ~job_id:record.id
                        ~worker_id:(owner record)
                    then (
                      Atomic.incr succeeded;
                      emit_event record ~started_s Succeeded)
                    else emit_event record ~started_s Lease_lost
                | Error error_msg, _ ->
                    handle_failure_outcome record ~started_s
                      ~backoff:spec.backoff ~error_msg))
  in

  let execute_record (record : Jobs.job_record) =
    let started_s = Eio.Time.now clock in
    match Jobs.Registry.lookup registry record.job_name with
    | None -> (
        let msg = "Unknown job: " ^ record.job_name in
        match config.unknown_job_policy with
        | Archive_immediately -> (
            match
              Jobs.archive_failed pool ~job_id:record.id
                ~worker_id:(owner record) ~last_error:msg
            with
            | Some fid ->
                Atomic.incr poison_archived;
                emit_event record ~started_s
                  (Archived_poison { failed_job_id = Some fid; error = msg })
            | None -> emit_event record ~started_s Lease_lost)
        | Retry_until_max_attempts ->
            handle_failure_outcome record ~started_s
              ~backoff:
                (Jobs.Exponential { base_s = 1.0; max_s = 60.0; jitter = true })
              ~error_msg:msg)
    | Some (Jobs.Registry.Packed spec) -> execute_spec spec record ~started_s
  in

  let fire_ready =
    let fired = Atomic.make false in
    fun () ->
      if Atomic.compare_and_set fired false true then
        Option.iter (fun cb -> cb ()) config.on_ready
  in

  let listener_snapshot_ref : (unit -> Pg_listener.stats) option ref =
    ref None
  in
  let hook_wakeups = Atomic.make 0 in

  let try_reserve_slot () =
    Eio.Mutex.use_rw ~protect:true mu (fun () ->
        if Atomic.get stopping then `Stop
        else
          match effective_max_jobs with
          | Some max_n when !reserved_claims >= max_n -> `Budget_full
          | _ ->
              incr reserved_claims;
              `Reserved !wakeup_gen)
  in

  let release_unclaimed_slot ~gen_before =
    Eio.Mutex.lock mu;
    Fun.protect
      ~finally:(fun () -> Eio.Mutex.unlock mu)
      (fun () ->
        reserved_claims := max 0 (!reserved_claims - 1);
        if config.once then `Once_empty
        else if Atomic.get stopping then `Stop
        else if !wakeup_gen <> gen_before then `Retry_now
        else (
          Eio.Condition.await wakeup_cond mu;
          `Retry_now))
  in

  let slot_loop () =
    let rec loop () =
      if Atomic.get stopping then ()
      else
        match try_reserve_slot () with
        | `Stop | `Budget_full -> ()
        | `Reserved gen_before -> (
            let claimed_opt =
              try
                Jobs.claim_next pool ~worker_id:(next_owner ())
                  ~queues:config.queues ~lease_s:config.default_lease_s
              with
              | Eio.Cancel.Cancelled _ as exn ->
                  Eio.Cancel.protect (fun () ->
                      Eio.Mutex.use_rw ~protect:true mu (fun () ->
                          reserved_claims := max 0 (!reserved_claims - 1)));
                  raise exn
              | _ when config.once ->
                  ignore (release_unclaimed_slot ~gen_before);
                  failwith "Queue worker could not claim a job"
              | _ ->
                  Eio.traceln
                    "Queue worker claim failed, waiting for the next poll";
                  None
            in
            match claimed_opt with
            | None -> (
                match release_unclaimed_slot ~gen_before with
                | `Once_empty -> request_stop Once_completed
                | `Stop -> ()
                | `Retry_now -> loop ())
            | Some record ->
                let total_claimed = Atomic.fetch_and_add claimed 1 + 1 in
                (try execute_record record with
                | Eio.Cancel.Cancelled _ as exn -> raise exn
                | _ when config.once ->
                    failwith "Queue worker could not finalize a job"
                | _ ->
                    Eio.traceln
                      "Queue worker could not finalize job %Ld, leaving it for \
                       lease recovery"
                      record.id;
                    Eio.Time.sleep clock (Float.max 0.01 config.poll_interval_s));
                (match effective_max_jobs with
                | Some max_n when total_claimed >= max_n ->
                    request_stop
                      (if config.once then Once_completed else Max_jobs_reached)
                | _ -> ());
                loop ())
    in
    loop ()
  in

  let all_slots_done_p, all_slots_done_u = Eio.Promise.create () in

  (* Run background fibers (listener, poll timer, stop watcher) and worker slots
     inside a scoped switch so every listener connection finishes before
     Worker.run returns. *)
  Eio.Switch.run (fun worker_sw ->
      (* 1. Start dedicated PostgreSQL LISTEN fiber and/or external wakeup hook if enabled *)
      let has_wakeup_hook = (not config.once) && Option.is_some wakeup_hook in
      if listen_enabled then (
        let uri =
          match config.listen_uri with
          | Some u -> u
          | None -> (Pool.Internal.config pool).uri
        in
        let app_name = "camavel_listener_" ^ config.worker_id in
        let lcfg =
          Pg_listener.default_config ~queues:config.queues
            ~application_name:app_name uri
        in
        let snap, listen_loop =
          Pg_listener.run ~clock ~stop:bg_stop_p ~on_wakeup:signal_wakeup
            ~on_ready:fire_ready ~config:lcfg
        in
        listener_snapshot_ref := Some snap;
        Eio.Fiber.fork ~sw:worker_sw listen_loop);
      (match (config.once, wakeup_hook) with
      | false, Some hook ->
          Eio.Fiber.fork ~sw:worker_sw (fun () ->
              try
                hook ~sw:worker_sw ~queues:config.queues ~stop:bg_stop_p
                  ~on_wakeup:(fun () ->
                    Atomic.incr hook_wakeups;
                    signal_wakeup ())
                  ~on_ready:fire_ready
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | _ -> fire_ready ())
      | _ -> ());
      if (not listen_enabled) && not has_wakeup_hook then fire_ready ();

      (* 2. Start jittered fallback poll timer when not in --once mode *)
      if not config.once then
        Eio.Fiber.fork ~sw:worker_sw (fun () ->
            let rec poll_loop () =
              if Eio.Promise.is_resolved bg_stop_p then ()
              else
                let factor = 0.85 +. Random.float 0.30 in
                let delay_s =
                  Float.max 0.01 (config.poll_interval_s *. factor)
                in
                let step =
                  Eio.Fiber.first
                    (fun () ->
                      Eio.Promise.await bg_stop_p;
                      `Stop)
                    (fun () ->
                      Eio.Time.sleep clock delay_s;
                      `Tick)
                in
                match step with
                | `Stop -> ()
                | `Tick ->
                    Atomic.incr poll_wakeups;
                    signal_wakeup ();
                    poll_loop ()
            in
            poll_loop ());

      (* 3. Run concurrent worker slots inside slots_sw with bounded drain on stop *)
      let active_slots = Atomic.make eff_concurrency in
      (try
         Eio.Switch.run (fun slots_sw ->
             (match stop with
             | None -> ()
             | Some stop_p ->
                 Eio.Fiber.fork ~sw:worker_sw (fun () ->
                     let trig =
                       Eio.Fiber.first
                         (fun () ->
                           Eio.Promise.await stop_p;
                           `External_stop)
                         (fun () ->
                           Eio.Promise.await all_slots_done_p;
                           `Slots_finished)
                     in
                     match trig with
                     | `Slots_finished -> ()
                     | `External_stop -> (
                         request_stop Stop_requested;
                         let drain_res =
                           Eio.Fiber.first
                             (fun () ->
                               Eio.Promise.await all_slots_done_p;
                               `Drained)
                             (fun () ->
                               Eio.Time.sleep clock config.drain_timeout_s;
                               `Timed_out)
                         in
                         match drain_res with
                         | `Drained -> ()
                         | `Timed_out ->
                             Atomic.set drained_cleanly false;
                             Eio.Switch.fail slots_sw Drain_timeout_exn)));
             for _ = 1 to eff_concurrency do
               Eio.Fiber.fork ~sw:slots_sw (fun () ->
                   Fun.protect
                     ~finally:(fun () ->
                       Eio.Cancel.protect (fun () ->
                           if Atomic.fetch_and_add active_slots (-1) = 1 then (
                             if not (Eio.Promise.is_resolved all_slots_done_p)
                             then Eio.Promise.resolve all_slots_done_u ();
                             stop_background ())))
                     slot_loop)
             done)
       with Drain_timeout_exn -> ());
      if not (Eio.Promise.is_resolved all_slots_done_p) then
        Eio.Promise.resolve all_slots_done_u ();
      stop_background ());

  let listen_wakeups, listen_reconnects =
    let pg_w, pg_r =
      match !listener_snapshot_ref with
      | None -> (0, 0)
      | Some snap ->
          let st = snap () in
          (st.listen_wakeups, st.reconnects)
    in
    (pg_w + Atomic.get hook_wakeups, pg_r)
  in
  let stop_reason =
    match Atomic.get stop_reason_ref with
    | Some r -> r
    | None ->
        if config.once then Once_completed
        else if Option.is_some config.max_jobs then Max_jobs_reached
        else Stop_requested
  in
  let elapsed_ms =
    Float.max 0.0 ((Eio.Time.now clock -. started_at) *. 1000.0)
  in
  {
    worker_id = config.worker_id;
    dialect;
    queues = config.queues;
    concurrency = config.concurrency;
    once = config.once;
    listen_enabled;
    stop_reason;
    drained_cleanly = Atomic.get drained_cleanly;
    claimed = Atomic.get claimed;
    succeeded = Atomic.get succeeded;
    retried = Atomic.get retried;
    failed_archived = Atomic.get failed_archived;
    poison_archived = Atomic.get poison_archived;
    lease_renewals = Atomic.get lease_renewals;
    released_on_shutdown = Atomic.get released_on_shutdown;
    listen_wakeups;
    listen_reconnects;
    poll_wakeups = Atomic.get poll_wakeups;
    elapsed_ms;
  }
