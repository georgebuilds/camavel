(** HTTPS JSON transactional mail driver supporting Resend and Postmark. *)

(** {1 Types and operations} *)

type provider =
  | Resend
      (** [POST /emails] with [Authorization: Bearer <token>] and
          [Idempotency-Key]. *)
  | Postmark
      (** [POST /email] with [X-Postmark-Server-Token: <token>] and
          [MessageStream]. *)

module Config : sig
  type t = {
    provider : provider;
    api_token : Camavel.Secret.t;
    endpoint : Uri.t;
    message_stream : string;  (** Used by [Postmark], default ["outbound"]. *)
    timeout_s : float;  (** Default [15.0] seconds. *)
  }

  val make :
    provider:provider ->
    api_token:Camavel.Secret.t ->
    ?endpoint:Uri.t ->
    ?message_stream:string ->
    ?timeout_s:float ->
    unit ->
    (t, Camavel.Config.Boot_error.t) result
  (** Default [endpoint]: ["https://api.resend.com/emails"] for [Resend] and
      ["https://api.postmarkapp.com/email"] for [Postmark]. *)

  val decode :
    Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result
  (** Decodes [MAIL_HTTP_PROVIDER] (["resend" | "postmark"]),
      [MAIL_HTTP_API_TOKEN], optional [MAIL_HTTP_ENDPOINT],
      [MAIL_HTTP_MESSAGE_STREAM] (default ["outbound"]), and
      [MAIL_HTTP_TIMEOUT_S]. *)

  val pp : Format.formatter -> t -> unit
end

type t

val encode_request_json :
  provider:provider ->
  message_stream:string ->
  Camavel.Mail.message ->
  (Yojson.Safe.t, Camavel.Mail.error) result

val make :
  config:Config.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?https:
    (Uri.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t) ->
  unit ->
  t

include Camavel.Mail.Driver.S with type driver := t
