(* MIT License. Pure authorization policy for starter Posts. *)

val can_edit :
  Camavel_http.Session.Principal.t -> Models.Publishing.post -> bool

val can_view :
  Camavel_http.Session.Principal.t -> Models.Publishing.post -> bool
