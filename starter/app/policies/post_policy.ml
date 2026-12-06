(* MIT License. Pure authorization policy for starter Posts. *)

let can_edit (principal : Camavel_http.Session.Principal.t)
    (post : Models.Publishing.post) =
  Camavel_shared.Ids.User_id.equal principal.user_id post.author_id

let can_view = can_edit
