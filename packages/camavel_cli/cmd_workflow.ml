(* MIT License. Durable workflow operator CLI subcommands:
   workflow:list, workflow:inspect, workflow:retry, workflow:cancel. *)

module Ws = Camavel_db.Workflow_store
module Jobs = Camavel_db.Jobs
module Tx = Camavel_db.Tx

let rfc3339 t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t
let json_opt_string = function None -> `Null | Some s -> `String s
let json_opt_ptime = function None -> `Null | Some t -> `String (rfc3339 t)

let json_of_stored_json = function
  | None -> `Null
  | Some s -> (
      try Yojson.Safe.from_string s with Yojson.Json_error _ -> `String s)

let make_error_result ~command ~code ~err_code ~message ?data ?details () =
  let item = { Cli_json.code = err_code; message; details } in
  let envelope = Cli_json.error_envelope ~command ?data ~errors:[ item ] () in
  (code, envelope, [ message ])

let resolve_database_url ~command db_url_opt =
  let raw_opt =
    match db_url_opt with
    | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
        | _ -> Project_context.read_dotenv_var ~key:"DATABASE_URL" ())
  in
  match raw_opt with
  | None ->
      Error
        (make_error_result ~command ~code:Exit_code.Config_error
           ~err_code:"missing_database_url"
           ~message:
             "Missing database URL: pass --database-url URI, set DATABASE_URL, \
              or define DATABASE_URL in .env."
           ())
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Error err ->
          Error
            (make_error_result ~command ~code:Exit_code.Config_error
               ~err_code:"invalid_database_url"
               ~message:(Camavel_db.Database_url.error_to_string err)
               ())
      | Ok parsed ->
          Ok (raw, Camavel_db.Database_url.expose_uri_for_driver parsed))

let with_db_pool ~command db_url_opt f =
  match resolve_database_url ~command db_url_opt with
  | Error res -> res
  | Ok (_raw, uri) -> (
      Ws.ensure_registered ();
      try
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let clock = Eio.Stdenv.clock env in
        let config =
          Camavel_db.Pool.default_config ~max_size:2 ~acquire_timeout_s:5.0 uri
        in
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config f
      with exn ->
        let msg =
          match exn with
          | Camavel_db.Error.Db_error { caqti_error; _ } ->
              Caqti_error.show caqti_error
          | other -> Printexc.to_string other
        in
        make_error_result ~command ~code:Exit_code.Runtime_io_error
          ~err_code:"database_io_error"
          ~message:(Printf.sprintf "Database operation failed: %s" msg)
          ())

let run_summary_to_json (r : Ws.run_record) =
  `Assoc
    [
      ("id", `String r.id);
      ("workflowName", `String r.workflow_name);
      ("workflowVersion", `Int r.workflow_version);
      ("idempotencyKey", `String r.idempotency_key);
      ("queue", `String r.queue);
      ("status", `String (Ws.run_status_to_string r.status));
      ("correlationId", json_opt_string r.correlation_id);
      ("wakeAt", json_opt_ptime r.wake_at);
      ("waitingEventName", json_opt_string r.waiting_event_name);
      ("createdAt", `String (rfc3339 r.created_at));
      ("updatedAt", `String (rfc3339 r.updated_at));
    ]

let run_detail_to_json (r : Ws.run_record) =
  `Assoc
    [
      ("id", `String r.id);
      ("workflowName", `String r.workflow_name);
      ("workflowVersion", `Int r.workflow_version);
      ("idempotencyKey", `String r.idempotency_key);
      ("queue", `String r.queue);
      ("status", `String (Ws.run_status_to_string r.status));
      ("input", json_of_stored_json (Some r.input_json));
      ("output", json_of_stored_json r.output_json);
      ("lastError", json_opt_string r.last_error);
      ("correlationId", json_opt_string r.correlation_id);
      ("traceparent", json_opt_string r.traceparent);
      ("wakeAt", json_opt_ptime r.wake_at);
      ("waitingEventName", json_opt_string r.waiting_event_name);
      ("waitingStepKey", json_opt_string r.waiting_step_key);
      ("cancelRequestedAt", json_opt_ptime r.cancel_requested_at);
      ("startedAt", json_opt_ptime r.started_at);
      ("completedAt", json_opt_ptime r.completed_at);
      ("createdAt", `String (rfc3339 r.created_at));
      ("updatedAt", `String (rfc3339 r.updated_at));
    ]

let step_to_json (s : Ws.step_record) =
  `Assoc
    [
      ("stepKey", `String s.step_key);
      ("stepKind", `String (Ws.step_kind_to_string s.step_kind));
      ("sequenceNo", `Int s.sequence_no);
      ("status", `String (Ws.step_status_to_string s.status));
      ("attempts", `Int s.attempts);
      ("maxAttempts", `Int s.max_attempts);
      ("hasCompensation", `Bool s.has_compensation);
      ("compensationAttempts", `Int s.compensation_attempts);
      ("output", json_of_stored_json s.output_json);
      ("lastError", json_opt_string s.last_error);
      ("compensationError", json_opt_string s.compensation_error);
    ]

let event_to_json (e : Ws.event_record) =
  `Assoc
    [
      ("id", `String (Int64.to_string e.id));
      ("eventName", `String e.event_name);
      ("consumedByStepKey", json_opt_string e.consumed_by_step_key);
      ("createdAt", `String (rfc3339 e.created_at));
    ]

let enqueue_workflow_tick_tx tx ~queue ~run_id =
  let spec =
    Jobs.make_spec ~name:Camavel.Workflow.tick_job_name ~queue
      ~payload_version:1 ~max_attempts:100 ~lease_s:30.0
      ~backoff:(Jobs.Fixed 0.1) ~contract:Camavel_shared.Contract.string
      ~encode_json:(fun id -> `Assoc [ ("runId", `String id) ])
      ~decode_json:(function
        | `Assoc kvs -> (
            match List.assoc_opt "runId" kvs with
            | Some (`String id) -> Ok id
            | _ -> Error "missing runId")
        | _ -> Error "expected object")
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  Jobs.enqueue tx spec run_id

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI (defaults to DATABASE_URL env var or .env).")

(* -------------------------------------------------------------------------- *)
(* 1. camavel workflow:list                                                   *)
(* -------------------------------------------------------------------------- *)

let list_entry () : Subcommand_registry.entry =
  let name = "workflow:list" in
  let synopsis = "List durable workflow runs ordered newest first." in
  let status_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "status" ] ~docv:"STATUS"
          ~doc:
            "Filter by run status (pending, running, sleeping, waiting_event, \
             compensating, completed, compensated, failed, cancelled).")
  in
  let workflow_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "workflow" ] ~docv:"NAME" ~doc:"Filter by exact workflow_name.")
  in
  let limit_arg =
    Cmdliner.Arg.(
      value & opt int 50
      & info [ "limit" ] ~docv:"N"
          ~doc:"Maximum number of runs to return (1..500, default 50).")
  in
  let action _json status_opt workflow_name limit db_url_opt =
    if limit < 1 || limit > 500 then
      make_error_result ~command:name ~code:Exit_code.Usage_error
        ~err_code:"invalid_limit"
        ~message:"--limit must be an integer between 1 and 500." ()
    else
      let status_res =
        match status_opt with
        | None -> Ok None
        | Some raw -> (
            match Ws.run_status_of_string raw with
            | Ok st -> Ok (Some st)
            | Error msg -> Error msg)
      in
      match status_res with
      | Error msg ->
          make_error_result ~command:name ~code:Exit_code.Usage_error
            ~err_code:"invalid_workflow_status" ~message:msg ()
      | Ok status ->
          with_db_pool ~command:name db_url_opt (fun pool ->
              let dialect_s =
                Camavel_db.Dialect.to_string (Camavel_db.Pool.dialect pool)
              in
              let runs = Ws.list_runs pool ?status ?workflow_name ~limit () in
              let data =
                `Assoc
                  [
                    ("dialect", `String dialect_s);
                    ("count", `Int (List.length runs));
                    ("runs", `List (List.map run_summary_to_json runs));
                  ]
              in
              let human =
                if runs = [] then
                  [ Printf.sprintf "No workflow runs found (%s)." dialect_s ]
                else
                  Printf.sprintf "Workflow runs (%d, %s):" (List.length runs)
                    dialect_s
                  :: List.map
                       (fun (r : Ws.run_record) ->
                         Printf.sprintf "  %s  %s v%d  [%s]  queue=%s  key=%s"
                           r.id r.workflow_name r.workflow_version
                           (Ws.run_status_to_string r.status)
                           r.queue r.idempotency_key)
                       runs
              in
              (Exit_code.Ok, Cli_json.ok_envelope ~command:name ~data, human))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ status_arg $ workflow_arg $ limit_arg
        $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 2. camavel workflow:inspect                                                *)
(* -------------------------------------------------------------------------- *)

let inspect_entry () : Subcommand_registry.entry =
  let name = "workflow:inspect" in
  let synopsis =
    "Inspect one durable workflow run, its memoized steps, and buffered events."
  in
  let run_id_arg =
    Cmdliner.Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"RUN_ID" ~doc:"Workflow run identifier.")
  in
  let action _json run_id db_url_opt =
    with_db_pool ~command:name db_url_opt (fun pool ->
        match Ws.find_run pool ~id:run_id with
        | None ->
            make_error_result ~command:name ~code:Exit_code.Validation_failed
              ~err_code:"workflow_run_not_found"
              ~message:(Printf.sprintf "Workflow run not found: %s" run_id)
              ~details:(`Assoc [ ("runId", `String run_id) ])
              ()
        | Some run ->
            let steps = Ws.list_steps pool ~run_id in
            let events = Ws.list_events pool ~run_id ~limit:100 () in
            let data =
              `Assoc
                [
                  ("run", run_detail_to_json run);
                  ("steps", `List (List.map step_to_json steps));
                  ("events", `List (List.map event_to_json events));
                ]
            in
            let rec scrub_json = function
              | `Assoc kvs ->
                  `Assoc
                    (List.map
                       (fun (k, v) ->
                         if Camavel.Telemetry.Redactor.is_sensitive_key k then
                           (k, `String "[REDACTED]")
                         else (k, scrub_json v))
                       kvs)
              | `List xs -> `List (List.map scrub_json xs)
              | other -> other
            in
            let data = scrub_json data in
            let redact_json_str s =
              try
                Yojson.Safe.from_string s |> scrub_json |> Yojson.Safe.to_string
              with _ -> "[unparseable]"
            in
            let header_lines =
              [
                Printf.sprintf "Workflow run: %s" run.id;
                Printf.sprintf "  workflow:       %s (v%d)" run.workflow_name
                  run.workflow_version;
                Printf.sprintf "  status:         %s"
                  (Ws.run_status_to_string run.status);
                Printf.sprintf "  queue:          %s" run.queue;
                Printf.sprintf "  idempotencyKey: %s" run.idempotency_key;
                Printf.sprintf "  correlationId:  %s"
                  (Option.value run.correlation_id ~default:"-");
                Printf.sprintf "  input:          %s"
                  (redact_json_str run.input_json);
              ]
            in
            let step_lines =
              "Steps:"
              ::
              (if steps = [] then [ "  (none)" ]
               else
                 List.map
                   (fun (s : Ws.step_record) ->
                     let out_str =
                       match s.output_json with
                       | None -> "-"
                       | Some j -> redact_json_str j
                     in
                     Printf.sprintf
                       "  #%d %s (%s) status=%s attempts=%d/%d comp=%b \
                        comp_attempts=%d output=%s"
                       s.sequence_no s.step_key
                       (Ws.step_kind_to_string s.step_kind)
                       (Ws.step_status_to_string s.status)
                       s.attempts s.max_attempts s.has_compensation
                       s.compensation_attempts out_str)
                   steps)
            in
            let event_lines =
              "Events:"
              ::
              (if events = [] then [ "  (none)" ]
               else
                 List.map
                   (fun (e : Ws.event_record) ->
                     Printf.sprintf "  #%Ld %s consumed_by=%s" e.id e.event_name
                       (Option.value e.consumed_by_step_key ~default:"-"))
                   events)
            in
            let human = header_lines @ step_lines @ event_lines in
            (Exit_code.Ok, Cli_json.ok_envelope ~command:name ~data, human))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(const action $ json_flag $ run_id_arg $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 3. camavel workflow:retry                                                  *)
(* -------------------------------------------------------------------------- *)

let retry_entry () : Subcommand_registry.entry =
  let name = "workflow:retry" in
  let synopsis =
    "Retry a failed durable workflow run while preserving completed memoized \
     steps."
  in
  let run_id_arg =
    Cmdliner.Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"RUN_ID" ~doc:"Failed workflow run identifier to retry.")
  in
  let action _json run_id db_url_opt =
    with_db_pool ~command:name db_url_opt (fun pool ->
        let now = Ptime_clock.now () in
        let res =
          Tx.transaction pool (fun tx ->
              match Ws.reset_failed_for_retry_tx tx ~run_id ~now with
              | `Not_found -> Error `Not_found
              | `Not_failed r ->
                  Error (`Not_failed (Ws.run_status_to_string r.status))
              | `Ready run ->
                  let tick_id =
                    enqueue_workflow_tick_tx tx ~queue:run.queue ~run_id:run.id
                  in
                  Ok (run, tick_id))
        in
        match res with
        | Error `Not_found ->
            make_error_result ~command:name ~code:Exit_code.Validation_failed
              ~err_code:"workflow_run_not_found"
              ~message:(Printf.sprintf "Workflow run not found: %s" run_id)
              ~details:(`Assoc [ ("runId", `String run_id) ])
              ()
        | Error (`Not_failed current_status) ->
            make_error_result ~command:name ~code:Exit_code.Validation_failed
              ~err_code:"workflow_run_not_failed"
              ~message:
                (Printf.sprintf
                   "Workflow run %s is in status '%s' and cannot be retried \
                    (expected 'failed')."
                   run_id current_status)
              ~details:
                (`Assoc
                   [
                     ("runId", `String run_id);
                     ("status", `String current_status);
                   ])
              ()
        | Ok (run, tick_id) ->
            let data =
              `Assoc
                [
                  ("runId", `String run.id);
                  ("previousStatus", `String "failed");
                  ("status", `String (Ws.run_status_to_string run.status));
                  ("tickJobId", `String (Int64.to_string tick_id));
                ]
            in
            let human =
              [
                Printf.sprintf
                  "Retried workflow run %s (failed -> %s, tick job #%Ld)."
                  run.id
                  (Ws.run_status_to_string run.status)
                  tick_id;
              ]
            in
            (Exit_code.Ok, Cli_json.ok_envelope ~command:name ~data, human))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(const action $ json_flag $ run_id_arg $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 4. camavel workflow:cancel                                                 *)
(* -------------------------------------------------------------------------- *)

let cancel_entry () : Subcommand_registry.entry =
  let name = "workflow:cancel" in
  let synopsis =
    "Cancel an active or parked workflow run and trigger reverse saga \
     compensation when required."
  in
  let run_id_arg =
    Cmdliner.Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"RUN_ID" ~doc:"Workflow run identifier to cancel.")
  in
  let reason_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "reason" ] ~docv:"TEXT"
          ~doc:"Optional operator cancellation reason recorded on the run.")
  in
  let action _json run_id reason db_url_opt =
    with_db_pool ~command:name db_url_opt (fun pool ->
        let now = Ptime_clock.now () in
        let res =
          Tx.transaction pool (fun tx ->
              match Ws.request_cancel_tx tx ~run_id ~reason ~now with
              | `Not_found -> Error `Not_found
              | `Already_terminal r ->
                  Error (`Already_terminal (Ws.run_status_to_string r.status))
              | `Updated run ->
                  let tick_opt =
                    if run.status = Ws.Compensating then
                      Some
                        (enqueue_workflow_tick_tx tx ~queue:run.queue
                           ~run_id:run.id)
                    else None
                  in
                  Ok (run, tick_opt))
        in
        match res with
        | Error `Not_found ->
            make_error_result ~command:name ~code:Exit_code.Validation_failed
              ~err_code:"workflow_run_not_found"
              ~message:(Printf.sprintf "Workflow run not found: %s" run_id)
              ~details:(`Assoc [ ("runId", `String run_id) ])
              ()
        | Error (`Already_terminal st) ->
            make_error_result ~command:name ~code:Exit_code.Validation_failed
              ~err_code:"workflow_run_already_terminal"
              ~message:
                (Printf.sprintf
                   "Workflow run %s is already in terminal status '%s'." run_id
                   st)
              ~details:
                (`Assoc [ ("runId", `String run_id); ("status", `String st) ])
              ()
        | Ok (run, tick_opt) ->
            let data =
              `Assoc
                [
                  ("runId", `String run.id);
                  ("status", `String (Ws.run_status_to_string run.status));
                  ( "tickJobId",
                    match tick_opt with
                    | None -> `Null
                    | Some id -> `String (Int64.to_string id) );
                  ("cancelRequestedAt", json_opt_ptime run.cancel_requested_at);
                ]
            in
            let human =
              [
                Printf.sprintf "Cancelled workflow run %s -> status=%s." run.id
                  (Ws.run_status_to_string run.status);
              ]
            in
            (Exit_code.Ok, Cli_json.ok_envelope ~command:name ~data, human))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ run_id_arg $ reason_arg $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let register_all reg =
  Subcommand_registry.register_or_replace reg (list_entry ());
  Subcommand_registry.register_or_replace reg (inspect_entry ());
  Subcommand_registry.register_or_replace reg (retry_entry ());
  Subcommand_registry.register_or_replace reg (cancel_entry ())
