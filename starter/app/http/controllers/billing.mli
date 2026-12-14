(* MIT License. Starter controllers for the 6-state /settings/billing surface,
   hosted Checkout & Billing Portal redirects, lifecycle mutations, and Stripe
   webhooks. *)

val show :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_show :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val start_checkout :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val open_portal :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val swap :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val update_quantity :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val cancel :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val resume :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val hosted_invoice :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val webhook :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t
