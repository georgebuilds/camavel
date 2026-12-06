type token

val token_to_string : token -> string
val token : Session.t -> token
val form_field_name : string
val header_name : string

val verify :
  allowed_origins:string list ->
  session:Session.t ->
  form_token:string option ->
  Http.Request.t ->
  (unit, [ `Missing_token | `Invalid_token | `Origin_mismatch ]) result

val xsrf_cookie_header : secure:bool -> Session.t -> string
