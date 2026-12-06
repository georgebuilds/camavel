(* MIT License. Pure offline authorization policy for starter post attachments. *)

open Camavel_http.Session
module Ids = Starter_shared.Ids

type visibility = Private | Team

let visibility_to_string = function Private -> "private" | Team -> "team"

let visibility_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "private" -> Ok Private
  | "team" -> Ok Team
  | other ->
      Error
        (Printf.sprintf
           "Attachment visibility must be \"private\" or \"team\" (got %S)."
           other)

type subject = {
  attachment_id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  post_author_id : Ids.User_id.t;
  post_team_slug : Ids.Team_slug.t;
  post_is_published : bool;
  uploaded_by : Ids.User_id.t option;
  visibility : visibility;
}

let post_is_published (post : Domain.Posts.post) =
  match post.status with
  | Domain.Posts.Post_status.Published _ -> true
  | Domain.Posts.Post_status.Draft -> false

let subject_of_post ~(post : Domain.Posts.post) ~attachment_id ~uploaded_by
    ~visibility : subject =
  {
    attachment_id;
    post_id = post.id;
    post_author_id = post.author_id;
    post_team_slug = Domain.Team_slug.to_shared_id post.team_slug;
    post_is_published = post_is_published post;
    uploaded_by;
    visibility;
  }

let is_owner_or_uploader user_id ~post_author_id ~uploaded_by =
  Ids.User_id.equal user_id post_author_id
  ||
  match uploaded_by with
  | Some uploader -> Ids.User_id.equal user_id uploader
  | None -> false

let team_check ~active_team ~post_team_slug =
  Camavel.Gate.allow_if
    (Ids.Team_slug.equal active_team post_team_slug)
    ~reason:"Attachments are scoped to their workspace team."

let upload ~(principal : Principal.t) ~active_team (post : Domain.Posts.post) =
  let post_team_slug = Domain.Team_slug.to_shared_id post.team_slug in
  let owner_check =
    Camavel.Gate.allow_if
      (Ids.User_id.equal principal.user_id post.author_id)
      ~reason:"Only the post author can upload attachments to this post."
  in
  Camavel.Gate.all [ team_check ~active_team ~post_team_slug; owner_check ]

let view_list ~(principal : Principal.t option) ~active_team
    (post : Domain.Posts.post) =
  match principal with
  | None -> Camavel.Gate.deny "Authentication is required to list attachments."
  | Some p ->
      let post_team_slug = Domain.Team_slug.to_shared_id post.team_slug in
      let draft_or_owner_check =
        Camavel.Gate.allow_if
          (post_is_published post || Ids.User_id.equal p.user_id post.author_id)
          ~reason:
            "Only the post author can list attachments on an unpublished draft \
             post."
      in
      Camavel.Gate.all
        [ team_check ~active_team ~post_team_slug; draft_or_owner_check ]

let download ~(principal : Principal.t option) ~active_team (subj : subject) =
  match principal with
  | None ->
      Camavel.Gate.deny "Authentication is required to download attachments."
  | Some p -> (
      let team_ok =
        team_check ~active_team ~post_team_slug:subj.post_team_slug
      in
      match subj.visibility with
      | Private ->
          let owner_check =
            Camavel.Gate.allow_if
              (is_owner_or_uploader p.user_id
                 ~post_author_id:subj.post_author_id
                 ~uploaded_by:subj.uploaded_by)
              ~reason:
                "Only the post author or uploader can download a private \
                 attachment."
          in
          Camavel.Gate.all [ team_ok; owner_check ]
      | Team ->
          let draft_or_owner_check =
            Camavel.Gate.allow_if
              (subj.post_is_published
              || is_owner_or_uploader p.user_id
                   ~post_author_id:subj.post_author_id
                   ~uploaded_by:subj.uploaded_by)
              ~reason:
                "Only the post author or uploader can download attachments on \
                 a draft post."
          in
          Camavel.Gate.all [ team_ok; draft_or_owner_check ])

let delete ~(principal : Principal.t) ~active_team (subj : subject) =
  let team_ok = team_check ~active_team ~post_team_slug:subj.post_team_slug in
  let owner_check =
    Camavel.Gate.allow_if
      (is_owner_or_uploader principal.user_id
         ~post_author_id:subj.post_author_id ~uploaded_by:subj.uploaded_by)
      ~reason:"Only the post author or uploader can delete this attachment."
  in
  Camavel.Gate.all [ team_ok; owner_check ]
