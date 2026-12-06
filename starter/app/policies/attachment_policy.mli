(* MIT License. Pure offline authorization policy for starter post attachments. *)

open Camavel_http.Session

type visibility = Private | Team

val visibility_to_string : visibility -> string
val visibility_of_string : string -> (visibility, string) result

type subject = {
  attachment_id : Starter_shared.Ids.Attachment_id.t;
  post_id : Starter_shared.Ids.Post_id.t;
  post_author_id : Starter_shared.Ids.User_id.t;
  post_team_slug : Starter_shared.Ids.Team_slug.t;
  post_is_published : bool;
  uploaded_by : Starter_shared.Ids.User_id.t option;
  visibility : visibility;
}

val upload : principal:Principal.t -> Domain.Posts.post -> Camavel.Gate.decision
(** Allows uploading attachments strictly when [principal.user_id] equals
    [post.author_id]. *)

val download :
  principal:Principal.t option ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  subject ->
  Camavel.Gate.decision
(** Enforces visibility and team boundaries without I/O:
    - [Private]: requires [Some p] where [p.user_id] matches [post_author_id] or
      [uploaded_by].
    - [Team]: requires [Some p] where [active_team = post_team_slug] and either
      [post_is_published] is [true] or [p.user_id] matches [post_author_id] or
      [uploaded_by]. *)

val delete : principal:Principal.t -> subject -> Camavel.Gate.decision
(** Allows deletion strictly when [principal.user_id] matches [post_author_id]
    or [uploaded_by]. *)
