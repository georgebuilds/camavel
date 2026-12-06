(* MIT License. In-process Eio Resend and Postmark transactional mail mock server. *)

type captured_api_call = {
  http_method : string;
  path : string;
  headers : (string * string) list;
  json_body : Yojson.Safe.t;
}

type t

val with_server :
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  expected_provider:Camavel_driver_smtp.Http_mail_driver.provider ->
  expected_token:string ->
  (t -> 'a) ->
  'a

val endpoint_uri : t -> Uri.t
val calls : t -> captured_api_call list
val fail_next : t -> status:int -> body_json:Yojson.Safe.t -> unit
