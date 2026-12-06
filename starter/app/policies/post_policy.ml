(* MIT License. Pure offline authorization policy for starter Posts. *)

open Camavel_http.Session
module Ids = Starter_shared.Ids

let is_author user_id (post : Domain.Posts.post) =
  Ids.User_id.equal user_id post.author_id

let same_team active_team (post : Domain.Posts.post) =
  Ids.Team_slug.equal active_team (Domain.Team_slug.to_shared_id post.team_slug)

let team_check active_team post =
  Camavel.Gate.allow_if
    (same_team active_team post)
    ~reason:"Posts are scoped to their workspace team."

let view ~(principal : Principal.t option) ~active_team
    (post : Domain.Posts.post) =
  let visibility_check =
    match post.status with
    | Domain.Posts.Post_status.Published _ -> Camavel.Gate.allow
    | Domain.Posts.Post_status.Draft -> (
        match principal with
        | Some p ->
            Camavel.Gate.allow_if (is_author p.user_id post)
              ~reason:"Only the author can view a draft post."
        | None ->
            Camavel.Gate.deny "Authentication is required to view a draft post."
        )
  in
  Camavel.Gate.all [ team_check active_team post; visibility_check ]

let create ~principal:_ ~active_team ~target_team =
  Camavel.Gate.allow_if
    (Ids.Team_slug.equal active_team target_team)
    ~reason:"You can only create posts in your active workspace team."

let update ~(principal : Principal.t) ~active_team (post : Domain.Posts.post) =
  let owner_check =
    Camavel.Gate.allow_if
      (is_author principal.user_id post)
      ~reason:"Only the post author can edit this post."
  in
  Camavel.Gate.all [ team_check active_team post; owner_check ]

let publish ~verified ~active_team (post : Domain.Posts.post) =
  let owner_check =
    Camavel.Gate.allow_if
      (is_author (Verified_principal.user_id verified) post)
      ~reason:"Only the post author can publish this post."
  in
  Camavel.Gate.all [ team_check active_team post; owner_check ]

let delete ~(principal : Principal.t) ~active_team (post : Domain.Posts.post) =
  let owner_check =
    Camavel.Gate.allow_if
      (is_author principal.user_id post)
      ~reason:"Only the post author can delete this post."
  in
  let verified_for_published =
    match post.status with
    | Domain.Posts.Post_status.Draft -> Camavel.Gate.allow
    | Domain.Posts.Post_status.Published _ ->
        Camavel.Gate.allow_if
          (Option.is_some principal.email_verified_at)
          ~reason:
            "A verified email address is required to delete a published post."
  in
  Camavel.Gate.all
    [ team_check active_team post; owner_check; verified_for_published ]

let can_edit ~active_team principal post =
  Camavel.Gate.is_allowed (update ~principal ~active_team post)
