(* MIT License. Transactional mail outbox enqueueing and worker dispatcher. *)

type status = Queued | Sent | Failed

type audit_row = {
  id : int64;
  job_id : Mail_mailable.Job_id.t;
  mailable_name : string;
  queue : string;
  payload_version : int;
  idempotency_key : string option;
  recipient_to : string;
  subject : string;
  status : status;
  driver : string option;
  provider_message_id : string option;
  last_error : string option;
  queued_at : string;
  sent_at : string option;
}

let status_of_string = function
  | "sent" -> Sent
  | "failed" -> Failed
  | _ -> Queued

let audit_row_type =
  let open Caqti_type in
  t2
    (t7 int64 int64 string string int32 (option string) string)
    (t7 string string (option string) (option string) (option string) string
       (option string))

let decode_audit_row
    ( ( id,
        job_id,
        mailable_name,
        queue,
        payload_version,
        idempotency_key,
        recipient_to ),
      ( subject,
        status_str,
        driver,
        provider_message_id,
        last_error,
        queued_at,
        sent_at ) ) =
  {
    id;
    job_id = Mail_mailable.Job_id.of_int64 job_id;
    mailable_name;
    queue;
    payload_version = Int32.to_int payload_version;
    idempotency_key;
    recipient_to;
    subject;
    status = status_of_string status_str;
    driver;
    provider_message_id;
    last_error;
    queued_at;
    sent_at;
  }

let insert_audit_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Mail.Outbox.insert_audit"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2 (t4 int64 string string int32) (t3 (option string) string string))
      ->. Caqti_type.unit
      @@ "INSERT INTO mail_outbox_audit (job_id, mailable_name, queue, \
          payload_version, idempotency_key, recipient_to, subject, status) \
          VALUES (?, ?, ?, ?, ?, ?, ?, 'queued')")

let find_job_id_by_idem_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Mail.Outbox.find_job_id_by_idempotency_key"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.int64)
      @@ "SELECT job_id FROM mail_outbox_audit WHERE idempotency_key = ?")

let find_by_job_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Mail.Outbox.find_by_job_id_pg"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at::text, sent_at::text FROM \
          mail_outbox_audit WHERE job_id = ?")

let find_by_job_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Mail.Outbox.find_by_job_id_sqlite"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at, sent_at FROM \
          mail_outbox_audit WHERE job_id = ?")

let find_by_idem_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Mail.Outbox.find_by_idem_pg"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at::text, sent_at::text FROM \
          mail_outbox_audit WHERE idempotency_key = ?")

let find_by_idem_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Mail.Outbox.find_by_idem_sqlite"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at, sent_at FROM \
          mail_outbox_audit WHERE idempotency_key = ?")

let find_pending_match_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Mail.Outbox.find_pending_match_pg"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at::text, sent_at::text FROM \
          mail_outbox_audit WHERE mailable_name = ? AND recipient_to = ? AND \
          subject = ? AND status IN ('queued', 'failed') ORDER BY id ASC LIMIT \
          1")

let find_pending_match_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Mail.Outbox.find_pending_match_sqlite"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at, sent_at FROM \
          mail_outbox_audit WHERE mailable_name = ? AND recipient_to = ? AND \
          subject = ? AND status IN ('queued', 'failed') ORDER BY id ASC LIMIT \
          1")

let list_recent_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Mail.Outbox.list_recent_pg"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->* audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at::text, sent_at::text FROM \
          mail_outbox_audit ORDER BY id DESC LIMIT ?")

let list_recent_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Mail.Outbox.list_recent_sqlite"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->* audit_row_type)
      @@ "SELECT id, job_id, mailable_name, queue, payload_version, \
          idempotency_key, recipient_to, subject, status, driver, \
          provider_message_id, last_error, queued_at, sent_at FROM \
          mail_outbox_audit ORDER BY id DESC LIMIT ?")

let mark_sent_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Mail.Outbox.mark_sent_pg"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string int64) ->. Caqti_type.unit)
      @@ "UPDATE mail_outbox_audit SET status = 'sent', driver = ?, \
          provider_message_id = ?, last_error = NULL, sent_at = \
          ?::text::timestamptz WHERE job_id = ?")

let mark_sent_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Mail.Outbox.mark_sent_sqlite"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string int64) ->. Caqti_type.unit)
      @@ "UPDATE mail_outbox_audit SET status = 'sent', driver = ?, \
          provider_message_id = ?, last_error = NULL, sent_at = ? WHERE job_id \
          = ?")

let mark_failed_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Mail.Outbox.mark_failed"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string int64) ->. Caqti_type.unit)
      @@ "UPDATE mail_outbox_audit SET status = 'failed', driver = ?, \
          last_error = ? WHERE job_id = ?")

let format_decode_errors (errs : Camavel_http.Contract_yojson.decode_error list)
    =
  errs
  |> List.map (fun (e : Camavel_http.Contract_yojson.decode_error) ->
      let p = String.concat "." e.path in
      if p = "" then e.message else p ^ ": " ^ e.message)
  |> String.concat "; "

let encode_envelope_json (m : 'a Mail_mailable.Mailable.t) (payload : 'a) =
  let idem = Option.map (fun fn -> fn payload) m.idempotency_key in
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("mailable", `String m.name);
      ("payloadVersion", `Int m.payload_version);
      ("idempotencyKey", match idem with Some k -> `String k | None -> `Null);
      ("data", Camavel_http.Contract_yojson.encode m.contract payload);
    ]

let decode_envelope_json (m : 'a Mail_mailable.Mailable.t)
    (json : Yojson.Safe.t) =
  let data_json =
    match json with
    | `Assoc fields -> (
        match List.assoc_opt "data" fields with Some d -> d | None -> json)
    | _ -> json
  in
  Camavel_http.Contract_yojson.decode m.contract data_json
  |> Result.map_error format_decode_errors

let recipients_to_csv (env : Mail_mailable.Envelope.t) =
  let addrs =
    if env.to_ <> [] then env.to_ else if env.cc <> [] then env.cc else env.bcc
  in
  String.concat ", " (List.map Mail_address.email addrs)

let validate_mailable_for_queue (m : 'a Mail_mailable.Mailable.t) (payload : 'a)
    =
  let ( let* ) = Result.bind in
  let* _ =
    match
      Mail_header.validate_custom ~name:"X-Camavel-Mailable" ~value:m.name
    with
    | Ok _ -> Ok ()
    | Error (`Invalid_header (k, msg)) -> Error (`Invalid_header (k, msg))
  in
  let* env = m.envelope payload in
  let idem = Option.map (fun fn -> fn payload) m.idempotency_key in
  let* () =
    match idem with
    | None -> Ok ()
    | Some k -> (
        match
          Mail_header.validate_custom ~name:"X-Camavel-Idempotency-Key" ~value:k
        with
        | Ok _ -> Ok ()
        | Error (`Invalid_header (n, msg)) -> Error (`Invalid_header (n, msg)))
  in
  Ok (env, idem)

let enqueue_only_spec (m : 'a Mail_mailable.Mailable.t) :
    'a Camavel_db.Jobs.spec =
  {
    name = "camavel.mail:" ^ m.name;
    queue = m.queue;
    payload_version = m.payload_version;
    contract = m.contract;
    encode_json = encode_envelope_json m;
    decode_json = decode_envelope_json m;
    max_attempts = m.max_attempts;
    lease_s = 30.0;
    backoff = m.backoff;
    handler = (fun _pool _payload -> Error "Unregistered mail outbox handler");
  }

let queue_checked ?available_at tx (m : 'a Mail_mailable.Mailable.t)
    (payload : 'a) =
  match validate_mailable_for_queue m payload with
  | Error _ as err -> err
  | Ok (env, idem) -> (
      let recipient_to = recipients_to_csv env in
      let spec = enqueue_only_spec m in
      let insert_pair sp_tx =
        let job_id = Camavel_db.Jobs.enqueue ?available_at sp_tx spec payload in
        Camavel_db.Query.exec ~name:"Camavel.Mail.Outbox.insert_audit" sp_tx
          insert_audit_req
          ( (job_id, m.name, m.queue, Int32.of_int m.payload_version),
            (idem, recipient_to, env.subject) );
        Ok (Mail_mailable.Job_id.of_int64 job_id)
      in
      match idem with
      | None -> insert_pair tx
      | Some key -> (
          match
            Camavel_db.Tx.savepoint_on_unique tx
              ~sqlite_columns:[ "mail_outbox_audit.idempotency_key" ]
              ~constraint_:"mail_outbox_audit_idempotency_key_key"
              (fun () -> `Duplicate_idempotency_key)
              insert_pair
          with
          | Ok jid -> Ok jid
          | Error `Duplicate_idempotency_key -> (
              match
                Camavel_db.Query.find_opt
                  ~name:"Camavel.Mail.Outbox.find_job_id_by_idempotency_key" tx
                  find_job_id_by_idem_req key
              with
              | Some existing_id ->
                  Ok (Mail_mailable.Job_id.of_int64 existing_id)
              | None ->
                  Error
                    (`Transport_failed
                       ("Duplicate idempotency_key detected but existing row \
                         was not found: " ^ key)))))

let queue tx m payload =
  match queue_checked tx m payload with
  | Ok jid -> jid
  | Error err -> raise (Mail_mailable.Invalid_mailable err)

let queue_later ~available_at tx m payload =
  match queue_checked ~available_at tx m payload with
  | Ok jid -> jid
  | Error err -> raise (Mail_mailable.Invalid_mailable err)

let find_by_job_id pool (job_id : Mail_mailable.Job_id.t) =
  let raw_id = Mail_mailable.Job_id.to_int64 job_id in
  let row_opt =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_by_job_id_pg" pool
          find_by_job_id_pg_req raw_id
    | Camavel_db.Dialect.Sqlite ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_by_job_id_sqlite" pool
          find_by_job_id_sqlite_req raw_id
  in
  Option.map decode_audit_row row_opt

let find_by_idem pool key =
  let row_opt =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_by_idem_pg" pool find_by_idem_pg_req
          key
    | Camavel_db.Dialect.Sqlite ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_by_idem_sqlite" pool
          find_by_idem_sqlite_req key
  in
  Option.map decode_audit_row row_opt

let find_pending_match pool ~mailable_name ~recipient_to ~subject =
  let row_opt =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_pending_match_pg" pool
          find_pending_match_pg_req
          (mailable_name, recipient_to, subject)
    | Camavel_db.Dialect.Sqlite ->
        Camavel_db.Query.On_pool.find_opt
          ~name:"Camavel.Mail.Outbox.find_pending_match_sqlite" pool
          find_pending_match_sqlite_req
          (mailable_name, recipient_to, subject)
  in
  Option.map decode_audit_row row_opt

let list_recent pool ?(limit = 50) () =
  let lim = Int64.of_int (max 1 (min 500 limit)) in
  let rows =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Camavel_db.Query.On_pool.collect_list
          ~name:"Camavel.Mail.Outbox.list_recent_pg" pool list_recent_pg_req lim
    | Camavel_db.Dialect.Sqlite ->
        Camavel_db.Query.On_pool.collect_list
          ~name:"Camavel.Mail.Outbox.list_recent_sqlite" pool
          list_recent_sqlite_req lim
  in
  List.map decode_audit_row rows

let mark_sent pool ~(job_id : Mail_mailable.Job_id.t) ~driver ~message_id
    ~sent_at_s =
  let raw_id = Mail_mailable.Job_id.to_int64 job_id in
  let sent_ptime =
    match Ptime.of_float_s sent_at_s with
    | Some t -> t
    | None -> Ptime_clock.now ()
  in
  let sent_iso = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 sent_ptime in
  match Camavel_db.Pool.dialect pool with
  | Camavel_db.Dialect.Postgres ->
      Camavel_db.Query.On_pool.exec ~name:"Camavel.Mail.Outbox.mark_sent_pg"
        pool mark_sent_pg_req
        (driver, message_id, sent_iso, raw_id)
  | Camavel_db.Dialect.Sqlite ->
      Camavel_db.Query.On_pool.exec ~name:"Camavel.Mail.Outbox.mark_sent_sqlite"
        pool mark_sent_sqlite_req
        (driver, message_id, sent_iso, raw_id)

let mark_failed pool ~(job_id : Mail_mailable.Job_id.t) ~driver ~error_msg =
  let raw_id = Mail_mailable.Job_id.to_int64 job_id in
  Camavel_db.Query.On_pool.exec ~name:"Camavel.Mail.Outbox.mark_failed" pool
    mark_failed_req
    (driver, error_msg, raw_id)

let job_spec ~config ~(mail : Mail_mailable.t) (m : 'a Mail_mailable.Mailable.t)
    : 'a Camavel_db.Jobs.spec =
  let handler pool payload =
    if Camavel_db.Tx.is_active_in_fiber () then
      Error (Mail_mailable.error_to_string `Mail_io_inside_transaction)
    else
      match validate_mailable_for_queue m payload with
      | Error err -> Error (Mail_mailable.error_to_string err)
      | Ok (env, idem) -> (
          let audit_opt =
            match idem with
            | Some key -> find_by_idem pool key
            | None ->
                find_pending_match pool ~mailable_name:m.name
                  ~recipient_to:(recipients_to_csv env) ~subject:env.subject
          in
          match audit_opt with
          | Some row when row.status = Sent ->
              (* Idempotency guard: already delivered; skip duplicate send. *)
              Ok ()
          | _ -> (
              match Mail_mailable.Render_context.of_config config with
              | Error err -> Error (Mail_mailable.error_to_string err)
              | Ok ctx -> (
                  match Mail_mailable.Mailable.to_message ~ctx m payload with
                  | Error err ->
                      let err_msg = Mail_mailable.error_to_string err in
                      Option.iter
                        (fun (row : audit_row) ->
                          mark_failed pool ~job_id:row.job_id
                            ~driver:mail.driver_name ~error_msg:err_msg)
                        audit_opt;
                      Error err_msg
                  | Ok msg -> (
                      match mail.send msg with
                      | Ok receipt ->
                          Option.iter
                            (fun (row : audit_row) ->
                              mark_sent pool ~job_id:row.job_id
                                ~driver:receipt.driver
                                ~message_id:receipt.message_id
                                ~sent_at_s:receipt.sent_at_s)
                            audit_opt;
                          Ok ()
                      | Error err ->
                          let err_msg = Mail_mailable.error_to_string err in
                          Option.iter
                            (fun (row : audit_row) ->
                              mark_failed pool ~job_id:row.job_id
                                ~driver:mail.driver_name ~error_msg:err_msg)
                            audit_opt;
                          Error err_msg))))
  in
  { (enqueue_only_spec m) with handler }

let register registry ~config ~mail m =
  Camavel_db.Jobs.Registry.register registry (job_spec ~config ~mail m)

let ensure_registered () =
  ignore
    ( insert_audit_req,
      find_job_id_by_idem_req,
      find_by_job_id_pg_req,
      find_by_job_id_sqlite_req,
      find_by_idem_pg_req,
      find_by_idem_sqlite_req,
      find_pending_match_pg_req,
      find_pending_match_sqlite_req,
      list_recent_pg_req,
      list_recent_sqlite_req,
      mark_sent_pg_req,
      mark_sent_sqlite_req,
      mark_failed_req )
