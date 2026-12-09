(** Typed transactional mail facade uniting mailables, CRLF header guards, local
    capture, durable outbox delivery, and dev inspection. *)

(** {1 Types and operations} *)

type address = { name : string option; email : string }

type message = {
  from_ : address;
  to_ : address list;
  cc : address list;
  bcc : address list;
  reply_to : address option;
  subject : string;
  html_body : string option;
  text_body : string;
  headers : (string * string) list;
  idempotency_key : string option;
}

type receipt = { message_id : string; driver : string; sent_at_s : float }

type error =
  [ `Invalid_recipient of string
  | `Invalid_header of string * string
  | `Empty_recipients
  | `Empty_text_body
  | `Empty_html_body
  | `Mail_io_inside_transaction
  | `Transport_failed of string ]

exception Invalid_mailable of error

type t = { driver_name : string; send : message -> (receipt, error) result }

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

val validate_message : message -> (unit, error) result
(** Defense-in-depth validator invoked by [Mailable.to_message], [Mail.queue],
    [Capture_driver], and [Fake]. Rejects empty recipient lists, blank
    [text_body], blank [Some html_body], and any ['\r'], ['\n'], ['\x00'], or
    C0/DEL control byte in addresses, [subject], or [headers]. *)

module Address : sig
  type t

  val make :
    ?name:string -> string -> (t, [ `Invalid_recipient of string ]) result
  (** Validates [email] (length 3..254, single ['@'], RFC 5322 unquoted
      local-part 1..64 bytes without leading/trailing/consecutive dots, domain
      labels [A-Za-z0-9-] separated by ['.'], and zero ['\r'], ['\n'], ['\x00'],
      spaces, or C0/DEL control bytes) and optional [name] (trimmed <= 255
      bytes, zero ['\r'], ['\n'], ['\x00'], or control bytes). *)

  val of_raw : address -> (t, [ `Invalid_recipient of string ]) result
  val to_raw : t -> address
  val email : t -> string
  val name : t -> string option

  val format_rfc5322 : t -> string
  (** Formats ["\"Escaped Name\" <user@domain>"] (escaping ['\\'] and ['"'])
      when [name] is [Some _], or ["user@domain"] when [name] is [None]. *)

  val contract : t Camavel_shared.Contract.t
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Header : sig
  val contains_forbidden_ctl : ?allow_htab:bool -> string -> bool
  (** Returns [true] if the string contains ['\r'] (0x0D), ['\n'] (0x0A),
      ['\x00'] (0x00), any byte in [0x01..0x1F] (except ['\t'] when
      [allow_htab = true]), or DEL ([0x7F]). *)

  val validate_subject :
    string -> (string, [ `Invalid_header of string * string ]) result
  (** Trims outer horizontal whitespace, rejects empty strings, strings
      exceeding 998 bytes, or strings where
      [contains_forbidden_ctl ~allow_htab:false] is [true]. *)

  val validate_custom :
    name:string ->
    value:string ->
    (string * string, [ `Invalid_header of string * string ]) result
  (** Enforces RFC 5322 [ftext] field names (length 1..126), rejects reserved
      envelope/MIME header names case-insensitively ([from], [to], [cc], [bcc],
      [reply-to], [subject], [date], [message-id], [mime-version],
      [content-type], [content-transfer-encoding], [return-path], [sender]), and
      rejects ['\r'], ['\n'], ['\x00'], C0/DEL bytes, or values exceeding 998
      bytes. *)
end

module Envelope : sig
  type t = private {
    from_ : Address.t option;
    to_ : Address.t list;
    cc : Address.t list;
    bcc : Address.t list;
    reply_to : Address.t option;
    subject : string;
    headers : (string * string) list;
  }

  val make :
    ?from_:Address.t ->
    to_:Address.t list ->
    ?cc:Address.t list ->
    ?bcc:Address.t list ->
    ?reply_to:Address.t ->
    ?headers:(string * string) list ->
    subject:string ->
    unit ->
    (t, error) result
end

module Render_context : sig
  type t = { app_name : string; app_url : string; default_from : Address.t }

  val of_config : Config.t -> (t, error) result
  val default_for_validation : t
end

module Mailable : sig
  type 'a t = {
    name : string;
    queue : string;
    payload_version : int;
    contract : 'a Camavel_shared.Contract.t;
    max_attempts : int;
    backoff : Camavel_db.Jobs.backoff;
    idempotency_key : ('a -> string) option;
    sensitive : bool;
    envelope : 'a -> (Envelope.t, error) result;
    render_html : Render_context.t -> 'a -> Camavel_html.node;
    render_text : Render_context.t -> 'a -> string;
  }

  val make :
    name:string ->
    ?queue:string ->
    ?payload_version:int ->
    ?max_attempts:int ->
    ?backoff:Camavel_db.Jobs.backoff ->
    ?idempotency_key:('a -> string) ->
    ?sensitive:bool ->
    contract:'a Camavel_shared.Contract.t ->
    envelope:('a -> (Envelope.t, error) result) ->
    render_html:(Render_context.t -> 'a -> Camavel_html.node) ->
    render_text:(Render_context.t -> 'a -> string) ->
    unit ->
    'a t
  (** Defaults: [queue = "mail"], [payload_version = 1], [max_attempts = 5],
      [backoff = Exponential { base_s = 1.0; max_s = 60.0; jitter = true }]. *)

  val to_message : ctx:Render_context.t -> 'a t -> 'a -> (message, error) result
  (** Resolves [envelope], fills [from_] from [ctx.default_from] when [None],
      attaches ["X-Camavel-Mailable", t.name] (and ["X-Camavel-Idempotency-Key"]
      when present), renders
      [Camavel_html.document (t.render_html ctx payload)], renders
      [t.render_text ctx payload], and runs [validate_message]. *)
end

module Job_id : sig
  type t

  val of_int64 : int64 -> t
  val to_int64 : t -> int64
  val to_string : t -> string
  val of_string : string -> (t, string) result
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Format.formatter -> t -> unit
end

val send_now :
  config:Config.t -> t -> 'a Mailable.t -> 'a -> (receipt, error) result
(** Synchronous post-commit mail delivery. Returns
    [Error `Mail_io_inside_transaction] immediately if
    [Camavel_db.Tx.is_active_in_fiber ()] is [true]. *)

val queue :
  ?app_key:Secret.t -> Camavel_db.Tx.t -> 'a Mailable.t -> 'a -> Job_id.t
(** Enqueues a mailable atomically inside [tx] onto [jobs] and
    [mail_outbox_audit]. Validates envelope, headers, recipients, and rendered
    bodies eagerly before inserting; raises [Invalid_mailable err] on failure.
    When [app_key] is supplied (required whenever [mailable.sensitive] is
    [true]), the payload is AEAD-encrypted before persistence in [jobs.payload].
*)

val queue_later :
  ?app_key:Secret.t ->
  available_at:Ptime.t ->
  Camavel_db.Tx.t ->
  'a Mailable.t ->
  'a ->
  Job_id.t

val queue_checked :
  ?app_key:Secret.t ->
  ?available_at:Ptime.t ->
  Camavel_db.Tx.t ->
  'a Mailable.t ->
  'a ->
  (Job_id.t, error) result

module Outbox : sig
  type status = Queued | Sent | Failed

  type audit_row = {
    id : int64;
    job_id : Job_id.t;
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

  val default_claim_stale_after_s : float

  val claim_for_send :
    ?now_s:float ->
    ?stale_after_s:float ->
    Camavel_db.Pool.t ->
    job_id:Job_id.t ->
    bool
  (** Claims an outbox row for delivery and reclaims a timestamped claim older
      than [stale_after_s]. [now_s] exists for deterministic tests. *)

  val job_spec :
    config:Config.t ->
    mail:t ->
    ?claim_stale_after_s:float ->
    'a Mailable.t ->
    'a Camavel_db.Jobs.spec
  (** Builds a [Camavel_db.Jobs.spec] with
      [name = "camavel.mail:" ^ mailable.name] whose handler checks
      [mail_outbox_audit] idempotency, renders and sends via [mail.send] outside
      any open [Tx.t], and updates [mail_outbox_audit]. Claims older than
      [claim_stale_after_s] are reclaimed, so delivery is at-least-once across a
      crash after the provider send and before [mark_sent]. *)

  val register :
    Camavel_db.Jobs.Registry.t ->
    config:Config.t ->
    mail:t ->
    ?claim_stale_after_s:float ->
    'a Mailable.t ->
    unit

  val find_by_job_id : Camavel_db.Pool.t -> Job_id.t -> audit_row option
  val list_recent : Camavel_db.Pool.t -> ?limit:int -> unit -> audit_row list
  val ensure_registered : unit -> unit
end

module Capture_driver : sig
  type link_source = Html_anchor of { label : string } | Plain_text
  type extracted_link = { url : string; source : link_source }

  type captured_entry = {
    id : string;
    message_id : string;
    captured_at : string;
    captured_at_s : float;
    mailable_name : string option;
    message : message;
    extracted_links : extracted_link list;
    eml_filename : string;
    eml_bytes : int;
  }

  val is_valid_entry_id : string -> bool
  (** Strict match against [^[0-9]{8}T[0-9]{9}Z-[0-9a-f]{32}$]. Rejects path
      separators, ['..'], whitespace, and arbitrary filenames. *)

  val extract_links :
    html_body:string option -> text_body:string -> extracted_link list

  val format_eml :
    entry_id:string -> message_id:string -> now:Ptime.t -> message -> string

  val make :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?max_entries:int ->
    dir:string ->
    unit ->
    t
  (** Default [max_entries = 200]. Stages [.eml] then [.json] in [<dir>/.tmp/]
      and renames atomically into [<dir>/]. *)

  val list :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    dir:string ->
    (captured_entry list, string) result
  (** Sorted newest-first ([id] descending). Ignores [.tmp] and non-matching
      files. *)

  val get :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    dir:string ->
    id:string ->
    (captured_entry option, string) result
  (** Returns [Ok None] immediately without touching disk if
      [is_valid_entry_id id] is [false]. *)

  val read_eml :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    dir:string ->
    id:string ->
    (string option, string) result

  val clear : fs:Eio.Fs.dir_ty Eio.Path.t -> dir:string -> (int, string) result
  (** Removes all valid [<id>.json] and [<id>.eml] pairs and returns the count
      of cleared deliveries. *)
end

val capture_local :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  dir:string ->
  t
(** Alias for [Capture_driver.make ~fs ~clock ~dir ()]. *)

module Dev_inspector : sig
  val handler :
    config:Config.t ->
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
    ?allow_remote_dev:bool ->
    unit ->
    Camavel_http.handler

  val router_entries :
    config:Config.t ->
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
    ?allow_remote_dev:bool ->
    unit ->
    'env Camavel_http.Router.entry list
end

module Fake : sig
  type handle

  val make : ?clock:float Eio.Time.clock_ty Eio.Resource.t -> unit -> handle
  val service : handle -> t
  val sent : handle -> (receipt * message) list
  val clear : handle -> unit
  val fail_next : handle -> error -> unit
end

val ensure_registered : unit -> unit

module Driver : sig
  module type S = sig
    type driver

    val driver_name : string
    val send : driver -> message -> (receipt, error) result
    val to_mail : driver -> t
  end

  val make :
    driver_name:string -> send:(message -> (receipt, error) result) -> t
  (** Constructs a [Mail.t] that runs [Mail.validate_message] before delegating
      to [send], guaranteeing defense-in-depth CRLF, NUL, recipient, and
      non-empty plain-text enforcement across every external mail driver. *)
end
