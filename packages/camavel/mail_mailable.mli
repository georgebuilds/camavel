(** Typed dual-body mailables, envelope validation, and transaction-guarded
    synchronous delivery. *)

(** {1 Types and operations} *)

type address = Mail_address.raw = { name : string option; email : string }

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

module Envelope : sig
  type t = private {
    from_ : Mail_address.t option;
    to_ : Mail_address.t list;
    cc : Mail_address.t list;
    bcc : Mail_address.t list;
    reply_to : Mail_address.t option;
    subject : string;
    headers : (string * string) list;
  }

  val make :
    ?from_:Mail_address.t ->
    to_:Mail_address.t list ->
    ?cc:Mail_address.t list ->
    ?bcc:Mail_address.t list ->
    ?reply_to:Mail_address.t ->
    ?headers:(string * string) list ->
    subject:string ->
    unit ->
    (t, error) result
end

module Render_context : sig
  type t = {
    app_name : string;
    app_url : string;
    default_from : Mail_address.t;
  }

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

  val to_message : ctx:Render_context.t -> 'a t -> 'a -> (message, error) result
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
