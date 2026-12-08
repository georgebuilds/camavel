(* Zero-PPX durable step workflow DSL built over Camavel_db.Workflow_store,
   Camavel_db.Tx, Camavel_db.Jobs, Camavel_db.Worker, and
   Camavel_db.Trace_context. *)

module Ws = Camavel_db.Workflow_store
module Jobs = Camavel_db.Jobs
module Tx = Camavel_db.Tx
module Trace_context = Camavel_db.Trace_context

let tick_job_name = "camavel.workflow.tick"

let validate_identifier ~kind s =
  let len = String.length s in
  let invalid () =
    invalid_arg
      (Printf.sprintf
         "Camavel.Workflow: invalid %s %S (must match \
          ^[a-z0-9][a-z0-9._:-]{0,127}$)"
         kind s)
  in
  if len = 0 || len > 128 then invalid ();
  let is_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
  let is_rest = function
    | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '-' -> true
    | _ -> false
  in
  if not (is_start s.[0]) then invalid ();
  for i = 1 to len - 1 do
    if not (is_rest s.[i]) then invalid ()
  done

let generate_run_id () =
  Rng_init.ensure ();
  let now_ms_f = Float.floor (Unix.gettimeofday () *. 1000.0) in
  let ms =
    if Float.is_finite now_ms_f && now_ms_f >= 0.0 then Int64.of_float now_ms_f
    else 0L
  in
  let rand = Mirage_crypto_rng.generate 10 in
  let r i = Char.code rand.[i] in
  let b0 = Int64.to_int (Int64.shift_right_logical ms 40) land 0xff in
  let b1 = Int64.to_int (Int64.shift_right_logical ms 32) land 0xff in
  let b2 = Int64.to_int (Int64.shift_right_logical ms 24) land 0xff in
  let b3 = Int64.to_int (Int64.shift_right_logical ms 16) land 0xff in
  let b4 = Int64.to_int (Int64.shift_right_logical ms 8) land 0xff in
  let b5 = Int64.to_int ms land 0xff in
  let b6 = r 0 land 0x0f lor 0x70 in
  let b7 = r 1 in
  let b8 = r 2 land 0x3f lor 0x80 in
  let b9 = r 3 in
  let b10 = r 4 in
  let b11 = r 5 in
  let b12 = r 6 in
  let b13 = r 7 in
  let b14 = r 8 in
  let b15 = r 9 in
  Printf.sprintf
    "wfr_%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
    b0 b1 b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12 b13 b14 b15

let ptime_of_clock clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some t -> t
  | None -> Ptime_clock.now ()

let add_seconds t secs =
  let safe = if Float.is_finite secs then Float.max 0.0 secs else 0.0 in
  match Ptime.Span.of_float_s safe with
  | None -> t
  | Some span -> Option.value (Ptime.add_span t span) ~default:t

let rfc3339_ms t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t

let parse_rfc3339_opt s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> Some t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> Some t
      | Error _ -> None)

let is_terminal = function
  | Ws.Completed | Ws.Compensated | Ws.Failed | Ws.Cancelled -> true
  | Ws.Pending | Ws.Running | Ws.Sleeping | Ws.Waiting_event | Ws.Compensating
    ->
      false

module Codec = struct
  type 'a t = {
    encode : 'a -> Yojson.Safe.t;
    decode : Yojson.Safe.t -> ('a, string) result;
  }

  let make ~encode ~decode = { encode; decode }
  let encode t v = t.encode v
  let decode t j = t.decode j

  let of_contract (contract : 'a Camavel_shared.Contract.t) =
    {
      encode = (fun v -> Camavel_http.Contract_yojson.encode contract v);
      decode =
        (fun json ->
          match Camavel_http.Contract_yojson.decode contract json with
          | Ok v -> Ok v
          | Error errs ->
              let msgs =
                List.map
                  (fun (e : Camavel_http.Contract_yojson.decode_error) ->
                    let p =
                      match e.path with
                      | [] -> "$"
                      | xs -> "$." ^ String.concat "." xs
                    in
                    Printf.sprintf "%s: %s" p e.message)
                  errs
              in
              Error (String.concat "; " msgs));
    }

  let unit =
    {
      encode = (fun () -> `Null);
      decode =
        (function `Null -> Ok () | _ -> Error "Expected JSON null for unit");
    }

  let string =
    {
      encode = (fun s -> `String s);
      decode =
        (function `String s -> Ok s | _ -> Error "Expected JSON string");
    }

  let int =
    {
      encode = (fun i -> `Int i);
      decode = (function `Int i -> Ok i | _ -> Error "Expected JSON integer");
    }

  let int64 =
    {
      encode = (fun i -> `String (Int64.to_string i));
      decode =
        (function
        | `String s -> (
            match Int64.of_string_opt s with
            | Some i -> Ok i
            | None -> Error ("Invalid int64 string: " ^ s))
        | `Int i -> Ok (Int64.of_int i)
        | `Intlit s -> (
            match Int64.of_string_opt s with
            | Some i -> Ok i
            | None -> Error ("Invalid int64 literal: " ^ s))
        | _ -> Error "Expected JSON int64");
    }

  let bool =
    {
      encode = (fun b -> `Bool b);
      decode = (function `Bool b -> Ok b | _ -> Error "Expected JSON boolean");
    }

  let yojson = { encode = Fun.id; decode = (fun j -> Ok j) }
end

module Retry = struct
  type t = { max_attempts : int; backoff : Jobs.backoff }

  let once = { max_attempts = 1; backoff = Jobs.Fixed 0.0 }

  let default =
    {
      max_attempts = 3;
      backoff = Jobs.Exponential { base_s = 1.0; max_s = 30.0; jitter = true };
    }

  let make ?(max_attempts = 3)
      ?(backoff =
        Jobs.Exponential { base_s = 1.0; max_s = 30.0; jitter = true }) () =
    if max_attempts < 1 then
      invalid_arg
        (Printf.sprintf
           "Camavel.Workflow.Retry.make: max_attempts must be >= 1 (got %d)"
           max_attempts);
    { max_attempts; backoff }
end

type lifecycle_event = {
  run_id : string;
  workflow_name : string;
  workflow_version : int;
  status : Ws.run_status;
  step_key : string option;
  correlation_id : string option;
  error : string option;
}

let make_tick_job_spec ~queue ?(lease_s = 30.0) ~handler () =
  Jobs.make_spec ~name:tick_job_name ~queue ~payload_version:1 ~max_attempts:100
    ~lease_s ~backoff:(Jobs.Fixed 0.1) ~contract:Camavel_shared.Contract.string
    ~encode_json:(fun run_id -> `Assoc [ ("runId", `String run_id) ])
    ~decode_json:(function
      | `Assoc kvs -> (
          match List.assoc_opt "runId" kvs with
          | Some (`String run_id) when String.length run_id > 0 -> Ok run_id
          | _ -> Error "Expected non-empty string field 'runId'")
      | _ -> Error "Expected JSON object with 'runId'")
    ~handler ()

let enqueue_tick_tx ?available_at ?(lease_s = 30.0) tx ~queue ~run_id =
  let spec =
    make_tick_job_spec ~queue ~lease_s ~handler:(fun _ _ -> Ok ()) ()
  in
  Jobs.enqueue ?available_at tx spec run_id

type exec_mode = Forward | Compensation_discovery

exception Workflow_suspended
exception Compensation_ready
exception Workflow_cancelled_mid_run
exception Step_terminal_failure of { step_key : string; error : string }

type compensator_entry = {
  step_key : string;
  sequence_no : int;
  fn : unit -> (unit, string) result;
}

module Context = struct
  type t = {
    run_id : string;
    workflow_name : string;
    workflow_version : int;
    queue : string;
    lease_s : float;
    correlation_id : string option;
    pool : Camavel_db.Pool.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    mode : exec_mode;
    seen_steps : (string, unit) Hashtbl.t;
    compensators : compensator_entry list ref;
    on_event : (lifecycle_event -> unit) option;
    mutable cancelling : bool;
  }

  let run_id t = t.run_id
  let workflow_name t = t.workflow_name
  let workflow_version t = t.workflow_version
  let correlation_id t = t.correlation_id
  let pool t = t.pool
  let clock t = t.clock
  let now t = ptime_of_clock t.clock
  let is_cancelling t = t.cancelling
end

let emit_event (ctx : Context.t) ~status ?step_key ?error () =
  match ctx.on_event with
  | None -> ()
  | Some cb -> (
      try
        cb
          {
            run_id = ctx.run_id;
            workflow_name = ctx.workflow_name;
            workflow_version = ctx.workflow_version;
            status;
            step_key;
            correlation_id = ctx.correlation_id;
            error;
          }
      with _ -> ())

let emit_event_direct ~on_event ~(run : Ws.run_record) ~status ?step_key ?error
    () =
  match on_event with
  | None -> ()
  | Some cb -> (
      try
        cb
          {
            run_id = run.id;
            workflow_name = run.workflow_name;
            workflow_version = run.workflow_version;
            status;
            step_key;
            correlation_id = run.correlation_id;
            error;
          }
      with _ -> ())

let register_step_seen (ctx : Context.t) ~name =
  validate_identifier ~kind:"step name" name;
  if Hashtbl.mem ctx.seen_steps name then
    invalid_arg
      (Printf.sprintf
         "Camavel.Workflow.Step: duplicate step name %S within workflow %S" name
         ctx.workflow_name);
  Hashtbl.add ctx.seen_steps name ()

let decode_step_json (codec : 'a Codec.t) ~step_key json_str =
  match Yojson.Safe.from_string json_str with
  | exception Yojson.Json_error msg ->
      failwith
        (Printf.sprintf "Workflow step %S stored invalid JSON: %s" step_key msg)
  | json -> (
      match codec.decode json with
      | Ok v -> v
      | Error msg ->
          failwith
            (Printf.sprintf "Workflow step %S codec decode failed: %s" step_key
               msg))

let extract_ts_field ~field json_opt =
  match json_opt with
  | None -> None
  | Some s -> (
      match Yojson.Safe.from_string s with
      | `Assoc kvs -> (
          match List.assoc_opt field kvs with
          | Some (`String ts) -> parse_rfc3339_opt ts
          | _ -> None)
      | _ -> None
      | exception _ -> None)

let wait_for_small_skew ~clock ~target ~now =
  let diff = Ptime.Span.to_float_s (Ptime.diff target now) in
  if diff <= 0.0 then true
  else if diff <= 0.5 then (
    Eio.Time.sleep clock diff;
    true)
  else false

module Step = struct
  let run (ctx : Context.t) ~name ~(codec : 'a Codec.t) ?(retry = Retry.once)
      ?compensate fn =
    register_step_seen ctx ~name;
    let existing =
      Result.get_ok
        (Tx.transaction ctx.pool (fun tx ->
             Ok (Ws.find_step_tx tx ~run_id:ctx.run_id ~step_key:name)))
    in
    let is_replayable_completed = function
      | Some (st : Ws.step_record) -> (
          match st.status with
          | Ws.Step_completed | Ws.Step_compensating | Ws.Step_compensated
          | Ws.Step_compensation_failed ->
              true
          | Ws.Step_running | Ws.Step_failed | Ws.Step_waiting -> false)
      | None -> false
    in
    if is_replayable_completed existing then (
      let st = Option.get existing in
      let json_str = Option.value st.output_json ~default:"null" in
      let value = decode_step_json codec ~step_key:name json_str in
      (match compensate with
      | Some comp_fn ->
          ctx.compensators :=
            {
              step_key = name;
              sequence_no = st.sequence_no;
              fn = (fun () -> comp_fn value);
            }
            :: !(ctx.compensators)
      | None -> ());
      value)
    else
      match ctx.mode with
      | Compensation_discovery -> raise Compensation_ready
      | Forward -> (
          (* Refresh cancellation flag before executing a fresh step *)
          let cancelled_now =
            Result.get_ok
              (Tx.transaction ctx.pool (fun tx ->
                   match Ws.find_run_tx tx ~id:ctx.run_id with
                   | Some r
                     when Option.is_some r.cancel_requested_at
                          || r.status = Ws.Compensating
                          || r.status = Ws.Cancelled ->
                       Ok true
                   | _ -> Ok false))
          in
          if cancelled_now then (
            ctx.cancelling <- true;
            raise Workflow_cancelled_mid_run);
          let now = Context.now ctx in
          let step_rec =
            Result.get_ok
              (Tx.transaction ctx.pool (fun tx ->
                   Ok
                     (Ws.upsert_step_started_tx tx ~run_id:ctx.run_id
                        ~step_key:name ~step_kind:Ws.Step_run
                        ~max_attempts:retry.max_attempts
                        ~has_compensation:(Option.is_some compensate)
                        ~now)))
          in
          let outcome =
            try fn () with
            | ( Eio.Cancel.Cancelled _ | Workflow_suspended | Compensation_ready
              | Workflow_cancelled_mid_run | Step_terminal_failure _ ) as exn ->
                raise exn
            | exn -> Error (Printexc.to_string exn)
          in
          match outcome with
          | Ok value ->
              let output_json = Yojson.Safe.to_string (codec.encode value) in
              let done_now = Context.now ctx in
              let completed_step =
                Result.get_ok
                  (Tx.transaction ctx.pool (fun tx ->
                       Ok
                         (Ws.complete_step_tx tx ~run_id:ctx.run_id
                            ~step_key:name ~output_json ~now:done_now)))
              in
              emit_event ctx ~status:Ws.Running ~step_key:name ();
              (match compensate with
              | Some comp_fn ->
                  ctx.compensators :=
                    {
                      step_key = name;
                      sequence_no = completed_step.sequence_no;
                      fn = (fun () -> comp_fn value);
                    }
                    :: !(ctx.compensators)
              | None -> ());
              value
          | Error err_msg ->
              let fail_now = Context.now ctx in
              if step_rec.attempts < retry.max_attempts then (
                let delay_s =
                  Jobs.compute_backoff_s retry.backoff
                    ~attempt:step_rec.attempts
                in
                let wake_at = add_seconds fail_now delay_s in
                Result.get_ok
                  (Tx.transaction ctx.pool (fun tx ->
                       ignore
                         (Ws.fail_step_tx tx ~run_id:ctx.run_id ~step_key:name
                            ~error:err_msg ~terminal:false ~now:fail_now);
                       ignore
                         (enqueue_tick_tx ~available_at:wake_at
                            ~lease_s:ctx.lease_s tx ~queue:ctx.queue
                            ~run_id:ctx.run_id);
                       Ok ()));
                raise Workflow_suspended)
              else (
                Result.get_ok
                  (Tx.transaction ctx.pool (fun tx ->
                       ignore
                         (Ws.fail_step_tx tx ~run_id:ctx.run_id ~step_key:name
                            ~error:err_msg ~terminal:true ~now:fail_now);
                       Ok ()));
                raise
                  (Step_terminal_failure { step_key = name; error = err_msg })))

  let sleep (ctx : Context.t) ~name ~duration_s =
    register_step_seen ctx ~name;
    let existing =
      Result.get_ok
        (Tx.transaction ctx.pool (fun tx ->
             Ok (Ws.find_step_tx tx ~run_id:ctx.run_id ~step_key:name)))
    in
    match existing with
    | Some st when st.status = Ws.Step_completed -> ()
    | _ when ctx.mode = Compensation_discovery -> raise Compensation_ready
    | Some st when st.status = Ws.Step_waiting -> (
        let now = Context.now ctx in
        match extract_ts_field ~field:"wakeAt" st.output_json with
        | Some wake_at ->
            if wait_for_small_skew ~clock:ctx.clock ~target:wake_at ~now then (
              let done_now = Context.now ctx in
              Result.get_ok
                (Tx.transaction ctx.pool (fun tx ->
                     ignore
                       (Ws.complete_step_tx tx ~run_id:ctx.run_id ~step_key:name
                          ~output_json:"null" ~now:done_now);
                     Ok ()));
              emit_event ctx ~status:Ws.Running ~step_key:name ())
            else raise Workflow_suspended
        | None ->
            Result.get_ok
              (Tx.transaction ctx.pool (fun tx ->
                   ignore
                     (Ws.complete_step_tx tx ~run_id:ctx.run_id ~step_key:name
                        ~output_json:"null" ~now);
                   Ok ()));
            emit_event ctx ~status:Ws.Running ~step_key:name ())
    | _ ->
        let now = Context.now ctx in
        let wake_at = add_seconds now duration_s in
        let meta_json =
          Yojson.Safe.to_string
            (`Assoc [ ("wakeAt", `String (rfc3339_ms wake_at)) ])
        in
        Result.get_ok
          (Tx.transaction ctx.pool (fun tx ->
               ignore
                 (Ws.upsert_step_started_tx tx ~run_id:ctx.run_id ~step_key:name
                    ~step_kind:Ws.Step_sleep ~max_attempts:1
                    ~has_compensation:false ~now);
               ignore
                 (Ws.park_step_waiting_tx tx ~run_id:ctx.run_id ~step_key:name
                    ~output_json:(Some meta_json) ~now);
               Ws.mark_run_sleeping_tx tx ~run_id:ctx.run_id ~step_key:name
                 ~wake_at ~now;
               ignore
                 (enqueue_tick_tx ~available_at:wake_at ~lease_s:ctx.lease_s tx
                    ~queue:ctx.queue ~run_id:ctx.run_id);
               Ok ()));
        emit_event ctx ~status:Ws.Sleeping ~step_key:name ();
        raise Workflow_suspended

  let wait_event (ctx : Context.t) ~name ~event_name ~(codec : 'a Codec.t)
      ?timeout_s () =
    register_step_seen ctx ~name;
    if String.length (String.trim event_name) = 0 then
      invalid_arg
        "Camavel.Workflow.Step.wait_event: event_name must not be empty";
    let existing =
      Result.get_ok
        (Tx.transaction ctx.pool (fun tx ->
             Ok (Ws.find_step_tx tx ~run_id:ctx.run_id ~step_key:name)))
    in
    match existing with
    | Some st when st.status = Ws.Step_completed -> (
        let raw = Option.value st.output_json ~default:"null" in
        match Yojson.Safe.from_string raw with
        | `Assoc kvs -> (
            match List.assoc_opt "status" kvs with
            | Some (`String "timed_out") -> Error `Timed_out
            | Some (`String "received") -> (
                match List.assoc_opt "payload" kvs with
                | Some pjson -> (
                    match codec.decode pjson with
                    | Ok v -> Ok v
                    | Error msg ->
                        failwith
                          (Printf.sprintf
                             "Workflow wait_event %S codec decode failed: %s"
                             name msg))
                | None ->
                    failwith
                      (Printf.sprintf
                         "Workflow wait_event %S missing payload field" name))
            | _ ->
                failwith
                  (Printf.sprintf
                     "Workflow wait_event %S malformed stored state" name))
        | _ ->
            failwith
              (Printf.sprintf "Workflow wait_event %S malformed stored JSON"
                 name))
    | _ when ctx.mode = Compensation_discovery -> raise Compensation_ready
    | _ -> (
        let now = Context.now ctx in
        let existing_deadline =
          match existing with
          | Some st when st.status = Ws.Step_waiting ->
              extract_ts_field ~field:"deadline" st.output_json
          | _ -> None
        in
        let outcome =
          Result.get_ok
            (Tx.transaction ctx.pool (fun tx ->
                 let st =
                   match
                     Ws.find_step_tx tx ~run_id:ctx.run_id ~step_key:name
                   with
                   | Some s -> s
                   | None ->
                       Ws.upsert_step_started_tx tx ~run_id:ctx.run_id
                         ~step_key:name ~step_kind:Ws.Step_wait_event
                         ~max_attempts:1 ~has_compensation:false ~now
                 in
                 match
                   Ws.claim_next_event_tx tx ~run_id:ctx.run_id ~event_name
                     ~step_key:name ~now
                 with
                 | Some ev -> (
                     match Yojson.Safe.from_string ev.payload_json with
                     | exception Yojson.Json_error msg ->
                         Ok (`Decode_error ("Invalid event JSON: " ^ msg))
                     | pjson -> (
                         match codec.decode pjson with
                         | Error msg -> Ok (`Decode_error msg)
                         | Ok decoded ->
                             let stored =
                               Yojson.Safe.to_string
                                 (`Assoc
                                    [
                                      ("status", `String "received");
                                      ("payload", pjson);
                                    ])
                             in
                             ignore
                               (Ws.complete_step_tx tx ~run_id:ctx.run_id
                                  ~step_key:name ~output_json:stored ~now);
                             Ok (`Received decoded)))
                 | None -> (
                     match existing_deadline with
                     | Some d
                       when Ptime.Span.to_float_s (Ptime.diff d now) <= 0.5 ->
                         Ok (`Check_timeout d)
                     | _ ->
                         let first_park = st.status <> Ws.Step_waiting in
                         let deadline_opt =
                           match existing_deadline with
                           | Some d -> Some d
                           | None ->
                               Option.map (fun s -> add_seconds now s) timeout_s
                         in
                         let meta_opt =
                           Option.map
                             (fun d ->
                               Yojson.Safe.to_string
                                 (`Assoc
                                    [ ("deadline", `String (rfc3339_ms d)) ]))
                             deadline_opt
                         in
                         ignore
                           (Ws.park_step_waiting_tx tx ~run_id:ctx.run_id
                              ~step_key:name ~output_json:meta_opt ~now);
                         Ws.mark_run_waiting_event_tx tx ~run_id:ctx.run_id
                           ~step_key:name ~event_name ~wake_at:deadline_opt ~now;
                         (match (first_park, deadline_opt) with
                         | true, Some d ->
                             ignore
                               (enqueue_tick_tx ~available_at:d
                                  ~lease_s:ctx.lease_s tx ~queue:ctx.queue
                                  ~run_id:ctx.run_id)
                         | _ -> ());
                         Ok `Parked)))
        in
        match outcome with
        | `Received v ->
            emit_event ctx ~status:Ws.Running ~step_key:name ();
            Ok v
        | `Decode_error msg ->
            Result.get_ok
              (Tx.transaction ctx.pool (fun tx ->
                   ignore
                     (Ws.fail_step_tx tx ~run_id:ctx.run_id ~step_key:name
                        ~error:msg ~terminal:true ~now:(Context.now ctx));
                   Ok ()));
            raise (Step_terminal_failure { step_key = name; error = msg })
        | `Check_timeout d -> (
            let _ = wait_for_small_skew ~clock:ctx.clock ~target:d ~now in
            let done_now = Context.now ctx in
            (* One last check if event arrived during tiny skew sleep *)
            let final =
              Result.get_ok
                (Tx.transaction ctx.pool (fun tx ->
                     match
                       Ws.claim_next_event_tx tx ~run_id:ctx.run_id ~event_name
                         ~step_key:name ~now:done_now
                     with
                     | Some ev -> (
                         match Yojson.Safe.from_string ev.payload_json with
                         | pjson -> (
                             match codec.decode pjson with
                             | Ok decoded ->
                                 let stored =
                                   Yojson.Safe.to_string
                                     (`Assoc
                                        [
                                          ("status", `String "received");
                                          ("payload", pjson);
                                        ])
                                 in
                                 ignore
                                   (Ws.complete_step_tx tx ~run_id:ctx.run_id
                                      ~step_key:name ~output_json:stored
                                      ~now:done_now);
                                 Ok (`Received decoded)
                             | Error msg -> Ok (`Decode_error msg))
                         | exception Yojson.Json_error msg ->
                             Ok (`Decode_error msg))
                     | None ->
                         ignore
                           (Ws.complete_step_tx tx ~run_id:ctx.run_id
                              ~step_key:name
                              ~output_json:{|{"status":"timed_out"}|}
                              ~now:done_now);
                         Ok `Timed_out))
            in
            match final with
            | `Received v ->
                emit_event ctx ~status:Ws.Running ~step_key:name ();
                Ok v
            | `Timed_out ->
                emit_event ctx ~status:Ws.Running ~step_key:name ();
                Error `Timed_out
            | `Decode_error msg ->
                raise (Step_terminal_failure { step_key = name; error = msg }))
        | `Parked ->
            emit_event ctx ~status:Ws.Waiting_event ~step_key:name ();
            raise Workflow_suspended)
end

type ('input, 'output) spec = {
  name : string;
  version : int;
  queue : string;
  lease_s : float;
  compensation_retry : Retry.t;
  input : 'input Codec.t;
  output : 'output Codec.t;
  run : Context.t -> 'input -> 'output;
}

let define ~name ~version ?(queue = "default") ?(lease_s = 30.0)
    ?(compensation_retry = Retry.default) ~input ~output ~run () =
  validate_identifier ~kind:"workflow name" name;
  if version < 1 then
    invalid_arg
      (Printf.sprintf
         "Camavel.Workflow.define: version must be >= 1 for %S (got %d)" name
         version);
  Jobs.validate_queue_name queue;
  if (not (Float.is_finite lease_s)) || lease_s <= 0.0 then
    invalid_arg
      (Printf.sprintf
         "Camavel.Workflow.define: lease_s must be > 0.0 for %S (got %f)" name
         lease_s);
  { name; version; queue; lease_s; compensation_retry; input; output; run }

let spec_name s = s.name
let spec_version s = s.version
let spec_queue s = s.queue

type start_result =
  | Started of Ws.run_record
  | Already_started of Ws.run_record

let start tx (spec : ('input, 'output) spec) ~idempotency_key input =
  if String.length (String.trim idempotency_key) = 0 then
    Error "Workflow idempotency_key must not be empty."
  else
    let id = generate_run_id () in
    let input_json = Yojson.Safe.to_string (spec.input.encode input) in
    let trace_context = Trace_context.current () in
    match
      Ws.create_run tx ~id ~workflow_name:spec.name
        ~workflow_version:spec.version ~idempotency_key ~queue:spec.queue
        ~input_json ~trace_context
    with
    | Ws.Created row ->
        ignore
          (enqueue_tick_tx ~lease_s:spec.lease_s tx ~queue:spec.queue
             ~run_id:row.id);
        Ok (Started row)
    | Ws.Existing row -> Ok (Already_started row)

type signal_outcome =
  | Delivered of { event_id : int64; woke_run : bool }
  | Duplicate_ignored of { event_id : int64 }

let signal tx ~run_id ~event_name ?idempotency_key ~(codec : 'a Codec.t) payload
    =
  match Ws.find_run_tx tx ~id:run_id with
  | None -> Error `Run_not_found
  | Some run when is_terminal run.status ->
      Error (`Run_terminal (Ws.run_status_to_string run.status))
  | Some run -> (
      let payload_json = Yojson.Safe.to_string (codec.encode payload) in
      match
        Ws.record_event_tx tx ~run_id ~event_name ~idempotency_key ~payload_json
      with
      | `Duplicate ev -> Ok (Duplicate_ignored { event_id = ev.id })
      | `Recorded ev ->
          let woke_run =
            if
              run.status = Ws.Waiting_event
              && Option.equal String.equal run.waiting_event_name
                   (Some event_name)
            then (
              let now = Ptime_clock.now () in
              ignore (Ws.mark_run_running_tx tx ~run_id ~now);
              ignore (enqueue_tick_tx tx ~queue:run.queue ~run_id);
              true)
            else false
          in
          Ok (Delivered { event_id = ev.id; woke_run }))

let cancel tx ~run_id ?reason () =
  let now = Ptime_clock.now () in
  match Ws.request_cancel_tx tx ~run_id ~reason ~now with
  | `Not_found -> Error `Run_not_found
  | `Already_terminal run ->
      Error (`Already_terminal (Ws.run_status_to_string run.status))
  | `Updated run ->
      if run.status = Ws.Compensating then
        ignore (enqueue_tick_tx tx ~queue:run.queue ~run_id);
      Ok run

type packed_spec = Packed : ('input, 'output) spec -> packed_spec

let restore_trace_context (run : Ws.run_record) : Trace_context.t option =
  match (run.traceparent, run.correlation_id) with
  | Some tp, cid_opt -> (
      match Trace_context.parse_traceparent tp with
      | Some parsed ->
          Some
            {
              Trace_context.correlation_id =
                Option.value cid_opt ~default:parsed.trace_id;
              trace_id = parsed.trace_id;
              span_id = parsed.parent_id;
              parent_span_id = Some parsed.parent_id;
              sampled = parsed.sampled;
            }
      | None ->
          Option.map
            (fun cid ->
              let tid =
                Option.value
                  (Trace_context.trace_id_of_request_id_opt cid)
                  ~default:"00000000000000000000000000000001"
              in
              {
                Trace_context.correlation_id = cid;
                trace_id = tid;
                span_id = "0000000000000001";
                parent_span_id = None;
                sampled = true;
              })
            cid_opt)
  | None, Some cid ->
      let tid =
        Option.value
          (Trace_context.trace_id_of_request_id_opt cid)
          ~default:"00000000000000000000000000000001"
      in
      Some
        {
          Trace_context.correlation_id = cid;
          trace_id = tid;
          span_id = "0000000000000001";
          parent_span_id = None;
          sampled = true;
        }
  | None, None -> None

let with_optional_trace tc_opt fn =
  match tc_opt with
  | None -> fn ()
  | Some tc -> Trace_context.with_context tc fn

let run_compensators ~pool ~clock ~(spec : ('i, 'o) spec) ~(run : Ws.run_record)
    ~on_event (compensators : compensator_entry list) =
  let sorted =
    List.sort (fun a b -> Int.compare b.sequence_no a.sequence_no) compensators
  in
  let db_steps = Ws.list_steps pool ~run_id:run.id in
  let find_db_step key =
    List.find_opt
      (fun (s : Ws.step_record) -> String.equal s.step_key key)
      db_steps
  in
  let rec loop = function
    | [] ->
        let now = ptime_of_clock clock in
        let final_status =
          Result.get_ok
            (Tx.transaction pool (fun tx ->
                 let fresh = Ws.find_run_tx tx ~id:run.id in
                 let is_cancel =
                   match fresh with
                   | Some r -> Option.is_some r.cancel_requested_at
                   | None -> Option.is_some run.cancel_requested_at
                 in
                 let st = if is_cancel then `Cancelled else `Compensated in
                 Ws.mark_run_terminal_tx tx ~run_id:run.id ~status:st
                   ~error:None ~now;
                 Ok st))
        in
        let run_status =
          match final_status with
          | `Cancelled -> Ws.Cancelled
          | `Compensated -> Ws.Compensated
        in
        emit_event_direct ~on_event ~run ~status:run_status ();
        Ok ()
    | entry :: rest -> (
        match find_db_step entry.step_key with
        | Some st when st.status = Ws.Step_compensated -> loop rest
        | _ -> (
            let start_now = ptime_of_clock clock in
            let step_rec =
              Result.get_ok
                (Tx.transaction pool (fun tx ->
                     Ok
                       (Ws.update_step_compensation_tx tx ~run_id:run.id
                          ~step_key:entry.step_key ~status:`Compensating
                          ~error:None ~now:start_now)))
            in
            let res =
              try entry.fn () with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn -> Error (Printexc.to_string exn)
            in
            match res with
            | Ok () ->
                let done_now = ptime_of_clock clock in
                Result.get_ok
                  (Tx.transaction pool (fun tx ->
                       ignore
                         (Ws.update_step_compensation_tx tx ~run_id:run.id
                            ~step_key:entry.step_key ~status:`Compensated
                            ~error:None ~now:done_now);
                       Ok ()));
                emit_event_direct ~on_event ~run ~status:Ws.Compensating
                  ~step_key:entry.step_key ();
                loop rest
            | Error err_msg ->
                let fail_now = ptime_of_clock clock in
                if
                  step_rec.compensation_attempts
                  < spec.compensation_retry.max_attempts
                then (
                  let delay_s =
                    Jobs.compute_backoff_s spec.compensation_retry.backoff
                      ~attempt:step_rec.compensation_attempts
                  in
                  let wake_at = add_seconds fail_now delay_s in
                  Result.get_ok
                    (Tx.transaction pool (fun tx ->
                         ignore
                           (Ws.update_step_compensation_tx tx ~run_id:run.id
                              ~step_key:entry.step_key
                              ~status:`Compensation_failed ~error:(Some err_msg)
                              ~now:fail_now);
                         ignore
                           (enqueue_tick_tx ~available_at:wake_at
                              ~lease_s:spec.lease_s tx ~queue:run.queue
                              ~run_id:run.id);
                         Ok ()));
                  Ok ())
                else
                  let full_err =
                    Printf.sprintf "Compensation failed for step %s: %s"
                      entry.step_key err_msg
                  in
                  Result.get_ok
                    (Tx.transaction pool (fun tx ->
                         ignore
                           (Ws.update_step_compensation_tx tx ~run_id:run.id
                              ~step_key:entry.step_key
                              ~status:`Compensation_failed ~error:(Some err_msg)
                              ~now:fail_now);
                         Ws.mark_run_terminal_tx tx ~run_id:run.id
                           ~status:`Failed ~error:(Some full_err) ~now:fail_now;
                         Ok ()));
                  emit_event_direct ~on_event ~run ~status:Ws.Failed
                    ~step_key:entry.step_key ~error:full_err ();
                  Ok ()))
  in
  loop sorted

let execute_spec ~pool ~clock ~on_event (Packed spec) (run : Ws.run_record) =
  let decode_input () =
    match Yojson.Safe.from_string run.input_json with
    | exception Yojson.Json_error msg ->
        Error ("Workflow input JSON invalid: " ^ msg)
    | json -> spec.input.decode json
  in
  match decode_input () with
  | Error msg ->
      let now = ptime_of_clock clock in
      Result.get_ok
        (Tx.transaction pool (fun tx ->
             Ws.mark_run_terminal_tx tx ~run_id:run.id ~status:`Failed
               ~error:(Some msg) ~now;
             Ok ()));
      emit_event_direct ~on_event ~run ~status:Ws.Failed ~error:msg ();
      Ok ()
  | Ok input_val -> (
      let make_ctx mode =
        {
          Context.run_id = run.id;
          workflow_name = run.workflow_name;
          workflow_version = run.workflow_version;
          queue = run.queue;
          lease_s = spec.lease_s;
          correlation_id = run.correlation_id;
          pool;
          clock;
          mode;
          seen_steps = Hashtbl.create 16;
          compensators = ref [];
          on_event;
          cancelling = Option.is_some run.cancel_requested_at;
        }
      in
      let run_discovery_and_compensate () =
        let ctx = make_ctx Compensation_discovery in
        (try ignore (spec.run ctx input_val) with Compensation_ready -> ());
        run_compensators ~pool ~clock ~spec ~run ~on_event !(ctx.compensators)
      in
      let now = ptime_of_clock clock in
      match run.status with
      | Ws.Completed | Ws.Compensated | Ws.Failed | Ws.Cancelled -> Ok ()
      | Ws.Compensating -> run_discovery_and_compensate ()
      | Ws.Sleeping -> (
          let ready =
            match run.wake_at with
            | None -> true
            | Some w -> wait_for_small_skew ~clock ~target:w ~now
          in
          if not ready then Ok ()
          else
            let transitioned =
              Result.get_ok
                (Tx.transaction pool (fun tx ->
                     let done_now = ptime_of_clock clock in
                     (match run.waiting_step_key with
                     | Some sk ->
                         ignore
                           (Ws.complete_step_tx tx ~run_id:run.id ~step_key:sk
                              ~output_json:"null" ~now:done_now)
                     | None -> ());
                     Ok (Ws.mark_run_running_tx tx ~run_id:run.id ~now:done_now)))
            in
            if not transitioned then Ok ()
            else
              let ctx = make_ctx Forward in
              try
                let output = spec.run ctx input_val in
                let output_json =
                  Yojson.Safe.to_string (spec.output.encode output)
                in
                let done_now = ptime_of_clock clock in
                Result.get_ok
                  (Tx.transaction pool (fun tx ->
                       Ws.mark_run_completed_tx tx ~run_id:run.id ~output_json
                         ~now:done_now;
                       Ok ()));
                emit_event ctx ~status:Ws.Completed ();
                Ok ()
              with
              | Workflow_suspended -> Ok ()
              | Workflow_cancelled_mid_run ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Cancelled ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Cancelled ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators)
              | Step_terminal_failure { step_key; error } ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Failed ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Failed ~step_key ~error ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ~step_key ~error ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators))
      | Ws.Waiting_event -> (
          let has_buffered_event =
            match run.waiting_event_name with
            | None -> false
            | Some ev_name ->
                let evs = Ws.list_events pool ~run_id:run.id ~limit:100 () in
                List.exists
                  (fun (e : Ws.event_record) ->
                    String.equal e.event_name ev_name
                    && Option.is_none e.consumed_by_step_key)
                  evs
          in
          let timed_out =
            match run.wake_at with
            | None -> false
            | Some w -> wait_for_small_skew ~clock ~target:w ~now
          in
          if (not has_buffered_event) && not timed_out then Ok ()
          else
            let transitioned =
              Result.get_ok
                (Tx.transaction pool (fun tx ->
                     Ok
                       (Ws.mark_run_running_tx tx ~run_id:run.id
                          ~now:(ptime_of_clock clock))))
            in
            if not transitioned then Ok ()
            else
              let ctx = make_ctx Forward in
              try
                let output = spec.run ctx input_val in
                let output_json =
                  Yojson.Safe.to_string (spec.output.encode output)
                in
                let done_now = ptime_of_clock clock in
                Result.get_ok
                  (Tx.transaction pool (fun tx ->
                       Ws.mark_run_completed_tx tx ~run_id:run.id ~output_json
                         ~now:done_now;
                       Ok ()));
                emit_event ctx ~status:Ws.Completed ();
                Ok ()
              with
              | Workflow_suspended -> Ok ()
              | Workflow_cancelled_mid_run ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Cancelled ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Cancelled ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators)
              | Step_terminal_failure { step_key; error } ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Failed ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Failed ~step_key ~error ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ~step_key ~error ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators))
      | Ws.Pending | Ws.Running -> (
          if Option.is_some run.cancel_requested_at then
            run_discovery_and_compensate ()
          else
            let transitioned =
              Result.get_ok
                (Tx.transaction pool (fun tx ->
                     Ok (Ws.mark_run_running_tx tx ~run_id:run.id ~now)))
            in
            if not transitioned then Ok ()
            else
              let ctx = make_ctx Forward in
              try
                let output = spec.run ctx input_val in
                let output_json =
                  Yojson.Safe.to_string (spec.output.encode output)
                in
                let done_now = ptime_of_clock clock in
                let finished_or_cancelled =
                  Result.get_ok
                    (Tx.transaction pool (fun tx ->
                         match Ws.find_run_tx tx ~id:run.id with
                         | Some r when Option.is_some r.cancel_requested_at ->
                             Ok `Cancelled
                         | _ ->
                             Ws.mark_run_completed_tx tx ~run_id:run.id
                               ~output_json ~now:done_now;
                             Ok `Completed))
                in
                match finished_or_cancelled with
                | `Completed ->
                    emit_event ctx ~status:Ws.Completed ();
                    Ok ()
                | `Cancelled ->
                    if !(ctx.compensators) = [] then (
                      Result.get_ok
                        (Tx.transaction pool (fun tx ->
                             Ws.mark_run_terminal_tx tx ~run_id:run.id
                               ~status:`Cancelled ~error:None ~now:done_now;
                             Ok ()));
                      emit_event ctx ~status:Ws.Cancelled ();
                      Ok ())
                    else (
                      Result.get_ok
                        (Tx.transaction pool (fun tx ->
                             Ws.mark_run_compensating_tx tx ~run_id:run.id
                               ~error:None ~now:done_now;
                             Ok ()));
                      emit_event ctx ~status:Ws.Compensating ();
                      run_compensators ~pool ~clock ~spec ~run ~on_event
                        !(ctx.compensators))
              with
              | Workflow_suspended -> Ok ()
              | Workflow_cancelled_mid_run ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Cancelled ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Cancelled ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:None ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators)
              | Step_terminal_failure { step_key; error } ->
                  if !(ctx.compensators) = [] then (
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_terminal_tx tx ~run_id:run.id
                             ~status:`Failed ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Failed ~step_key ~error ();
                    Ok ())
                  else
                    let t_now = ptime_of_clock clock in
                    Result.get_ok
                      (Tx.transaction pool (fun tx ->
                           Ws.mark_run_compensating_tx tx ~run_id:run.id
                             ~error:(Some error) ~now:t_now;
                           Ok ()));
                    emit_event ctx ~status:Ws.Compensating ~step_key ~error ();
                    run_compensators ~pool ~clock ~spec ~run ~on_event
                      !(ctx.compensators)))

module Registry = struct
  type t = (string * int, packed_spec) Hashtbl.t

  let create () = Hashtbl.create 16

  let register tbl (spec : ('i, 'o) spec) =
    Hashtbl.replace tbl (spec.name, spec.version) (Packed spec)

  let names tbl =
    Hashtbl.to_seq_keys tbl |> List.of_seq
    |> List.sort (fun (n1, v1) (n2, v2) ->
        let c = String.compare n1 n2 in
        if c <> 0 then c else Int.compare v1 v2)

  let register_on_jobs_registry ~jobs_registry ~workflow_registry ~clock
      ?on_event () =
    Ws.ensure_registered ();
    let handler pool run_id =
      match Ws.find_run pool ~id:run_id with
      | None -> Ok ()
      | Some run when is_terminal run.status -> Ok ()
      | Some run -> (
          match
            Hashtbl.find_opt workflow_registry
              (run.workflow_name, run.workflow_version)
          with
          | None ->
              Error
                (Printf.sprintf "Unregistered workflow %s (version %d)"
                   run.workflow_name run.workflow_version)
          | Some packed ->
              let tc_opt = restore_trace_context run in
              with_optional_trace tc_opt (fun () ->
                  execute_spec ~pool ~clock ~on_event packed run))
    in
    let effective_lease_s =
      Hashtbl.fold
        (fun _ (Packed s) acc ->
          match acc with
          | None -> Some s.lease_s
          | Some cur -> Some (Float.min cur s.lease_s))
        workflow_registry None
      |> Option.value ~default:30.0
    in
    let job_spec =
      make_tick_job_spec ~queue:"default" ~lease_s:effective_lease_s ~handler ()
    in
    Jobs.Registry.register jobs_registry job_spec
end

(** Deterministic seams for workflow codec and validation tests. Not part of the
    stable public API. *)
module For_tests = struct
  let encode = Codec.encode
  let decode = Codec.decode
end
