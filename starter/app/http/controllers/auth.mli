(* MIT License. Starter authentication controllers for Inertia v3 and HTMX 2. *)

val register_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val register_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val login_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val login_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val logout :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val forgot_password_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val forgot_password_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val reset_password_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val reset_password_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_register_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_register_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_login_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_login_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_logout :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_forgot_password_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_forgot_password_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_reset_password_show :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t

val html_reset_password_store :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t
