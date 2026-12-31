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

let claim_for_send_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Mail.Outbox.claim_for_send"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string int64) ->? Caqti_type.int64)
      @@ "UPDATE mail_outbox_audit SET driver = ? WHERE job_id = ? AND status \
          IN ('queued', 'failed') AND (driver IS NULL OR driver NOT LIKE \
          'claiming:%') RETURNING job_id")

let reclaim_for_send_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Mail.Outbox.reclaim_for_send"
    ~module_path:"packages/camavel/mail_outbox.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string int64 string) ->? Caqti_type.int64)
      @@ "UPDATE mail_outbox_audit SET driver = ? WHERE job_id = ? AND driver \
          = ? AND status IN ('queued', 'failed') RETURNING job_id")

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
          last_error = ? WHERE job_id = ? AND status <> 'sent'")

let format_decode_errors (errs : Camavel_http.Contract_yojson.decode_error list)
    =
  errs
  |> List.map (fun (e : Camavel_http.Contract_yojson.decode_error) ->
      let p = String.concat "." e.path in
      if p = "" then e.message else p ^ ": " ^ e.message)
  |> String.concat "; "

let sealed_wire_prefix = "v1."
let sealed_nonce_len = 12
let sealed_tag_len = Mirage_crypto.Chacha20.tag_size

let derive_outbox_key (app_key : Secret.t) =
  let raw =
    Secret.derive_subkey app_key ~context:"camavel.mail.outbox.v1" ~bytes_len:32
  in
  Mirage_crypto.Chacha20.of_secret raw

let seal_json_data ~app_key ~mailable_name (data_json : Yojson.Safe.t) =
  Rng_init.ensure ();
  let key = derive_outbox_key app_key in
  let nonce = Mirage_crypto_rng.generate sealed_nonce_len in
  let adata = "camavel.mail.outbox.v1:" ^ mailable_name in
  let plaintext = Yojson.Safe.to_string data_json in
  let ciphertext =
    Mirage_crypto.Chacha20.authenticate_encrypt ~key ~nonce ~adata plaintext
  in
  let b64 =
    Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
      (nonce ^ ciphertext)
  in
  sealed_wire_prefix ^ b64

let unseal_json_data ~keys ~mailable_name (sealed : string) =
  if not (String.starts_with ~prefix:sealed_wire_prefix sealed) then
    Error "Malformed sealed outbox payload prefix"
  else
    let pfx_len = String.length sealed_wire_prefix in
    let b64 = String.sub sealed pfx_len (String.length sealed - pfx_len) in
    match Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet b64 with
    | Error _ -> Error "Malformed Base64url in sealed outbox payload"
    | Ok decoded ->
        let total_len = String.length decoded in
        if total_len < sealed_nonce_len + sealed_tag_len then
          Error "Truncated sealed outbox payload"
        else
          let nonce = String.sub decoded 0 sealed_nonce_len in
          let ct =
            String.sub decoded sealed_nonce_len (total_len - sealed_nonce_len)
          in
          let adata = "camavel.mail.outbox.v1:" ^ mailable_name in
          let rec try_keys = function
            | [] -> Error "Failed to decrypt sealed outbox payload"
            | app_key :: rest -> (
                let key = derive_outbox_key app_key in
                match
                  Mirage_crypto.Chacha20.authenticate_decrypt ~key ~nonce ~adata
                    ct
                with
                | Some plaintext -> (
                    match Yojson.Safe.from_string plaintext with
                    | json -> Ok json
                    | exception Yojson.Json_error msg ->
                        Error ("Invalid JSON in sealed outbox payload: " ^ msg))
                | None -> try_keys rest)
          in
          try_keys keys

let encode_envelope_json ?app_key (m : 'a Mail_mailable.Mailable.t)
    (payload : 'a) =
  let idem = Option.map (fun fn -> fn payload) m.idempotency_key in
  let encoded_data = Camavel_http.Contract_yojson.encode m.contract payload in
  let data_field =
    match app_key with
    | Some k ->
        ( "sealedData",
          `String (seal_json_data ~app_key:k ~mailable_name:m.name encoded_data)
        )
    | None -> ("data", encoded_data)
  in
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("mailable", `String m.name);
      ("payloadVersion", `Int m.payload_version);
      ("idempotencyKey", match idem with Some k -> `String k | None -> `Null);
      data_field;
    ]

let decode_envelope_json ?(keys = []) (m : 'a Mail_mailable.Mailable.t)
    (json : Yojson.Safe.t) =
  let data_res =
    match json with
    | `Assoc fields -> (
        match List.assoc_opt "sealedData" fields with
        | Some (`String sealed) ->
            unseal_json_data ~keys ~mailable_name:m.name sealed
        | Some _ -> Error "sealedData must be a string"
        | None -> (
            match List.assoc_opt "data" fields with
            | Some d -> Ok d
            | None -> Ok json))
    | _ -> Ok json
  in
  match data_res with
  | Error _ as err -> err
  | Ok data_json ->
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
  let* _msg =
    try
      Mail_mailable.Mailable.to_message
        ~ctx:Mail_mailable.Render_context.default_for_validation m payload
    with Invalid_argument msg -> Error (`Invalid_header ("render", msg))
  in
  Ok (env, idem)

let enqueue_only_spec ?app_key (m : 'a Mail_mailable.Mailable.t) :
    'a Camavel_db.Jobs.spec =
  {
    name = "camavel.mail:" ^ m.name;
    queue = m.queue;
    payload_version = m.payload_version;
    upcasters = [];
    contract = m.contract;
    encode_json = encode_envelope_json ?app_key m;
    decode_json =
      decode_envelope_json
        ~keys:(match app_key with Some k -> [ k ] | None -> [])
        m;
    max_attempts = m.max_attempts;
    lease_s = 30.0;
    backoff = m.backoff;
    handler = (fun _pool _payload -> Error "Unregistered mail outbox handler");
  }

let queue_checked ?app_key ?available_at tx (m : 'a Mail_mailable.Mailable.t)
    (payload : 'a) =
  if m.sensitive && Option.is_none app_key then
    Error
      (`Invalid_header
         ( "X-Camavel-App-Key",
           "Sensitive mailable requires ~app_key when queued to encrypt \
            payload secrets at rest" ))
  else
    match validate_mailable_for_queue m payload with
    | Error _ as err -> err
    | Ok (env, idem) -> (
        let recipient_to = recipients_to_csv env in
        let spec = enqueue_only_spec ?app_key m in
        let insert_pair sp_tx =
          let job_id =
            Camavel_db.Jobs.enqueue ?available_at sp_tx spec payload
          in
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
                    ~name:"Camavel.Mail.Outbox.find_job_id_by_idempotency_key"
                    tx find_job_id_by_idem_req key
                with
                | Some existing_id ->
                    Ok (Mail_mailable.Job_id.of_int64 existing_id)
                | None ->
                    (* Under PostgreSQL REPEATABLE READ / SERIALIZABLE, a row
                       committed concurrently by another transaction is not
                       visible in this snapshot; the savepoint already rolled
                       back our duplicate job insert. *)
                    Ok (Mail_mailable.Job_id.of_int64 0L))))

let queue ?app_key tx m payload =
  match queue_checked ?app_key tx m payload with
  | Ok jid -> jid
  | Error err -> raise (Mail_mailable.Invalid_mailable err)

let queue_later ?app_key ~available_at tx m payload =
  match queue_checked ?app_key ~available_at tx m payload with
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

let default_claim_stale_after_s = 900.0
let claim_counter = Atomic.make 0

let validate_claim_stale_after_s stale_after_s =
  if (not (Float.is_finite stale_after_s)) || stale_after_s <= 0.0 then
    invalid_arg
      "Camavel.Mail.Outbox.claim_for_send: stale_after_s must be finite and \
       positive"

let fresh_claim_driver ~now_s =
  if (not (Float.is_finite now_s)) || now_s < 0.0 then
    invalid_arg
      "Camavel.Mail.Outbox.claim_for_send: now_s must be finite and \
       non-negative";
  let n = Atomic.fetch_and_add claim_counter 1 + 1 in
  let claimed_at_ms = Int64.of_float (Float.floor (now_s *. 1000.0)) in
  Printf.sprintf "claiming:%Ld:%d:%d" claimed_at_ms (Unix.getpid ()) n

let claim_marker_timestamp marker =
  if not (String.starts_with ~prefix:"claiming:" marker) then None
  else
    match String.split_on_char ':' marker with
    | [ "claiming"; claimed_at_ms; _pid; _seq ] -> (
        match Int64.of_string_opt claimed_at_ms with
        | Some ms -> Some (Int64.to_float ms /. 1000.0)
        | None -> None)
    | _ -> None

let is_stale_claim ~now_s ~stale_after_s marker =
  match claim_marker_timestamp marker with
  | Some claimed_at_s ->
      Float.compare now_s (claimed_at_s +. stale_after_s) >= 0
  | None -> false

let claim_for_send ?(now_s = Unix.gettimeofday ())
    ?(stale_after_s = default_claim_stale_after_s) pool
    ~(job_id : Mail_mailable.Job_id.t) =
  validate_claim_stale_after_s stale_after_s;
  let raw_id = Mail_mailable.Job_id.to_int64 job_id in
  let marker = fresh_claim_driver ~now_s in
  match
    Camavel_db.Query.On_pool.find_opt ~name:"Camavel.Mail.Outbox.claim_for_send"
      pool claim_for_send_req (marker, raw_id)
  with
  | Some _ -> true
  | None -> (
      match find_by_job_id pool job_id with
      | Some row when row.status = Queued || row.status = Failed -> (
          match row.driver with
          | Some old_marker when is_stale_claim ~now_s ~stale_after_s old_marker
            ->
              Option.is_some
                (Camavel_db.Query.On_pool.find_opt
                   ~name:"Camavel.Mail.Outbox.reclaim_for_send" pool
                   reclaim_for_send_req
                   (marker, raw_id, old_marker))
          | _ -> false)
      | _ -> false)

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

(* Delivery guarantee: the claim marker is written before the external send.
   A claim at or past the configured stale timeout may be reclaimed by another
   worker, so a crash after the provider accepts the message but before
   [mark_sent] can deliver the message twice. This is the accepted
   at-least-once tradeoff; [mark_failed] clears the claim for a controlled
   retry. *)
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

(* Marks the audit row failed and replaces the claim marker with the delivery
   driver, allowing the next attempt to claim the row immediately instead of
   waiting for the stale timeout. *)
let mark_failed pool ~(job_id : Mail_mailable.Job_id.t) ~driver ~error_msg =
  let raw_id = Mail_mailable.Job_id.to_int64 job_id in
  Camavel_db.Query.On_pool.exec ~name:"Camavel.Mail.Outbox.mark_failed" pool
    mark_failed_req
    (driver, error_msg, raw_id)

let job_spec ~(config : Config.t) ~(mail : Mail_mailable.t)
    ?(claim_stale_after_s = default_claim_stale_after_s)
    (m : 'a Mail_mailable.Mailable.t) : 'a Camavel_db.Jobs.spec =
  validate_claim_stale_after_s claim_stale_after_s;
  let all_keys = [ config.app_key ] in
  let handler pool payload =
    if Camavel_db.Tx.is_active_in_fiber () then
      Error (Mail_mailable.error_to_string `Mail_io_inside_transaction)
    else
      match validate_mailable_for_queue m payload with
      | Error err -> Error (Mail_mailable.error_to_string err)
      | Ok (_env, idem) -> (
          let audit_res =
            match Camavel_db.Jobs.current_job_id () with
            | Some jid ->
                Ok (find_by_job_id pool (Mail_mailable.Job_id.of_int64 jid))
            | None -> (
                match idem with
                | Some key -> Ok (find_by_idem pool key)
                | None ->
                    Error
                      "Camavel.Mail.Outbox: missing Jobs.current_job_id () \
                       context for non-idempotent mailable")
          in
          match audit_res with
          | Error msg -> Error msg
          | Ok (Some row) when row.status = Sent ->
              (* Idempotency guard: already delivered; skip duplicate send. *)
              Ok ()
          | Ok audit_opt -> (
              let claimed_ok =
                match audit_opt with
                | None -> Ok true
                | Some row -> (
                    if
                      claim_for_send ~stale_after_s:claim_stale_after_s pool
                        ~job_id:row.job_id
                    then Ok true
                    else
                      match find_by_job_id pool row.job_id with
                      | Some fresh when fresh.status = Sent -> Ok false
                      | Some fresh
                        when match
                               Option.bind fresh.driver claim_marker_timestamp
                             with
                             | None -> false
                             | Some claimed_at ->
                                 let delay_s =
                                   Float.max 0.01
                                     (claimed_at +. claim_stale_after_s
                                    -. Unix.gettimeofday ())
                                 in
                                 Camavel_db.Jobs.defer_current ~delay_s ->
                          Ok false
                      | _ ->
                          Error
                            "Mail delivery is already claimed by another worker"
                    )
              in
              match claimed_ok with
              | Error msg -> Error msg
              | Ok false -> Ok ()
              | Ok true ->
                  let settled = ref false in
                  Fun.protect
                    ~finally:(fun () ->
                      if not !settled then
                        Eio.Cancel.protect (fun () ->
                            Option.iter
                              (fun (row : audit_row) ->
                                try
                                  mark_failed pool ~job_id:row.job_id
                                    ~driver:mail.driver_name
                                    ~error_msg:"Mail delivery interrupted"
                                with _ -> ())
                              audit_opt))
                    (fun () ->
                      match Mail_mailable.Render_context.of_config config with
                      | Error err ->
                          let err_msg = Mail_mailable.error_to_string err in
                          settled := true;
                          Option.iter
                            (fun (row : audit_row) ->
                              mark_failed pool ~job_id:row.job_id
                                ~driver:mail.driver_name ~error_msg:err_msg)
                            audit_opt;
                          Error err_msg
                      | Ok ctx -> (
                          match
                            Mail_mailable.Mailable.to_message ~ctx m payload
                          with
                          | Error err ->
                              let err_msg = Mail_mailable.error_to_string err in
                              settled := true;
                              Option.iter
                                (fun (row : audit_row) ->
                                  mark_failed pool ~job_id:row.job_id
                                    ~driver:mail.driver_name ~error_msg:err_msg)
                                audit_opt;
                              Error err_msg
                          | Ok msg -> (
                              match mail.send msg with
                              | Ok receipt ->
                                  settled := true;
                                  Option.iter
                                    (fun (row : audit_row) ->
                                      mark_sent pool ~job_id:row.job_id
                                        ~driver:receipt.driver
                                        ~message_id:receipt.message_id
                                        ~sent_at_s:receipt.sent_at_s)
                                    audit_opt;
                                  Ok ()
                              | Error err ->
                                  let err_msg =
                                    Mail_mailable.error_to_string err
                                  in
                                  settled := true;
                                  Option.iter
                                    (fun (row : audit_row) ->
                                      mark_failed pool ~job_id:row.job_id
                                        ~driver:mail.driver_name
                                        ~error_msg:err_msg)
                                    audit_opt;
                                  Error err_msg)))))
  in
  let base = enqueue_only_spec ~app_key:config.app_key m in
  { base with decode_json = decode_envelope_json ~keys:all_keys m; handler }

let register registry ~config ~mail ?claim_stale_after_s m =
  Camavel_db.Jobs.Registry.register registry
    (job_spec ~config ~mail ?claim_stale_after_s m)

let ensure_registered () =
  ignore
    ( insert_audit_req,
      find_job_id_by_idem_req,
      find_by_job_id_pg_req,
      find_by_job_id_sqlite_req,
      find_by_idem_pg_req,
      find_by_idem_sqlite_req,
      claim_for_send_req,
      reclaim_for_send_req,
      list_recent_pg_req,
      list_recent_sqlite_req,
      mark_sent_pg_req,
      mark_sent_sqlite_req,
      mark_failed_req )
