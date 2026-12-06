(* MIT License. Pure offline authorization policy for starter Posts. *)

open Camavel_http.Session

val view :
  principal:Principal.t option ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Allows viewing when [post.team_slug = active_team] and either [post.status]
    is [Published _] or [principal] matches [post.author_id]. Denies cross-team
    access and other authors' drafts. *)

val create :
  principal:Principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  target_team:Starter_shared.Ids.Team_slug.t ->
  Camavel.Gate.decision
(** Allows creation when [target_team] equals [active_team]. *)

val update :
  principal:Principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Allows editing strictly when [post.team_slug = active_team] and
    [principal.user_id] equals [post.author_id]. *)

val publish :
  verified:Verified_principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Statically requires a [Verified_principal.t] witness and allows publishing
    strictly when [post.team_slug = active_team] and
    [Verified_principal.user_id verified] equals [post.author_id]. *)

val delete :
  principal:Principal.t ->
  active_team:Starter_shared.Ids.Team_slug.t ->
  Domain.Posts.post ->
  Camavel.Gate.decision
(** Allows deletion when [post.team_slug = active_team], [principal.user_id]
    equals [post.author_id], and additionally requires
    [Option.is_some principal.email_verified_at] when the post is already
    published. *)

val can_edit :
  active_team:Starter_shared.Ids.Team_slug.t ->
  Principal.t ->
  Domain.Posts.post ->
  bool
(** Convenience boolean alias equal to
    [Camavel.Gate.is_allowed (update ~principal ~active_team post)]. *)
