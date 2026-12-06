(* MIT License. Pure zero-PPX Camavel_html + HTMX 2 views for /html/* auth flows. *)

module Fe = Camavel_http.Field_errors

type login_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  remember_me : bool;
  intended_path : string option;
  errors : Fe.t;
  flash_success : string option;
  retry_after_seconds : int option;
}

type register_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  min_password_bytes : int;
  errors : Fe.t;
  retry_after_seconds : int option;
}

type forgot_password_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  errors : Fe.t;
  flash_success : string option;
  retry_after_seconds : int option;
}

type reset_password_vm = {
  csrf_token : Camavel_http.Csrf.token;
  token_value : string;
  email_hint : string option;
  min_password_bytes : int;
  errors : Fe.t;
  retry_after_seconds : int option;
}

val render_login_partial : login_vm -> string
val render_login_page : login_vm -> string
val render_register_partial : register_vm -> string
val render_register_page : register_vm -> string
val render_forgot_password_partial : forgot_password_vm -> string
val render_forgot_password_page : forgot_password_vm -> string
val render_reset_password_partial : reset_password_vm -> string
val render_reset_password_page : reset_password_vm -> string
