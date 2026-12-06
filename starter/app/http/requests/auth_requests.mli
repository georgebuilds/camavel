(* MIT License. Applicative JSON and HTML form decoders for starter auth requests. *)

module Fe = Camavel_http.Field_errors

type register_input = {
  email : string;
  password : string;
  password_confirmation : string;
}

type login_input = {
  email : string;
  password : string;
  remember_me : bool;
  intended : string option;
}

type forgot_password_input = { email : string }

type reset_password_input = {
  token : string;
  password : string;
  password_confirmation : string;
}

val decode_register_json : Yojson.Safe.t -> (register_input, Fe.t) result
val decode_register_form : (string * string list) list -> register_input
val decode_login_json : Yojson.Safe.t -> (login_input, Fe.t) result
val decode_login_form : (string * string list) list -> login_input

val decode_forgot_password_json :
  Yojson.Safe.t -> (forgot_password_input, Fe.t) result

val decode_forgot_password_form :
  (string * string list) list -> forgot_password_input

val decode_reset_password_json :
  Yojson.Safe.t -> (reset_password_input, Fe.t) result

val decode_reset_password_form :
  (string * string list) list -> reset_password_input
