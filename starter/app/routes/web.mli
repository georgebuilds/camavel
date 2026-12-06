(* MIT License. Web route bindings for starter Posts CRUD and HTMX companion. *)

val bindings : Http.Context.t Camavel_http.Router.entry list

val dev_entries :
  config:Camavel.Config.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
  unit ->
  Http.Context.t Camavel_http.Router.entry list
