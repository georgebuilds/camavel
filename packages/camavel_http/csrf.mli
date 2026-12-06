type token

type error =
  [ `Missing_token
  | `Invalid_token
  | `Origin_mismatch of string
  | `Cross_site_fetch ]

val form_field_name : string
(** Equal to ["_csrf"]. *)

val header_name : string
(** Equal to ["X-CSRF-Token"]. *)

val xsrf_header_name : string
(** Equal to ["X-XSRF-Token"]. *)

val xsrf_cookie_name : string
(** Equal to ["XSRF-TOKEN"]. *)

val token : Session.t -> token
val token_to_string : token -> string
val xsrf_cookie_header : secure:bool -> Session.t -> string

val verify :
  allowed_origins:string list ->
  session:Session.t ->
  ?form_token:string ->
  Request.t ->
  (unit, error) result

val error_response : Request.t -> error -> Response.t
(** Emits HTTP [419] JSON when [Accept] includes ["application/json"] or
    [X-Inertia: true], and HTTP [419] text/HTML otherwise. *)

val pp_error : Format.formatter -> error -> unit
