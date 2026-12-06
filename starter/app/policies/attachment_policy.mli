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

val subject_of_post :
  post:Domain.Posts.post ->
  attachment_id:Starter_shared.Ids.Attachment_id.t ->
  uploaded_by:Starter_shared.Ids.User_id.t option ->
  visibility:visibility ->
  subject
(** Builds a policy {!subject} from a loaded post and attachment metadata. *)

val upload :
  principal:Principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Allows uploading attachments strictly when [post.team_slug = active_team]
    and [principal.user_id] equals [post.author_id]. *)

val view_list :
  principal:Principal.t option ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Allows listing attachments on [post] strictly when [Some p] is present,
    [post.team_slug = active_team], and either [post.status] is [Published _] or
    [p.user_id] equals [post.author_id]. *)

val download :
  principal:Principal.t option ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  subject ->
  Camavel.Gate.decision
(** Enforces visibility, workspace team, and draft-post isolation without I/O:
    - [Private]: requires [Some p] where [active_team = post_team_slug] and
      [p.user_id] matches [post_author_id] or [uploaded_by].
    - [Team]: requires [Some p] where [active_team = post_team_slug] and either
      [post_is_published] is [true] or [p.user_id] matches [post_author_id] or
      [uploaded_by]. *)

val delete :
  principal:Principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  subject ->
  Camavel.Gate.decision
(** Allows deletion strictly when [active_team = post_team_slug] and
    [principal.user_id] matches [post_author_id] or [uploaded_by]. *)
