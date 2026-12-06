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
type error = [ `Invalid_recipient of string | `Transport_failed of string ]
type t = { driver_name : string; send : message -> (receipt, error) result }

val capture_local :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  dir:string ->
  t
(** Writes each sent message atomically as JSON to [<dir>/<message_id>.json]. *)

module Fake : sig
  type handle

  val make : ?clock:float Eio.Time.clock_ty Eio.Resource.t -> unit -> handle
  val service : handle -> t
  val sent : handle -> (receipt * message) list
  val clear : handle -> unit
  val fail_next : handle -> error -> unit
end

val pp_error : Format.formatter -> error -> unit
