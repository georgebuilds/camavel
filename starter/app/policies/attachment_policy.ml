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

let is_owner_or_uploader user_id ~post_author_id ~uploaded_by =
  Ids.User_id.equal user_id post_author_id
  ||
  match uploaded_by with
  | Some uploader -> Ids.User_id.equal user_id uploader
  | None -> false

let upload ~(principal : Principal.t) (post : Domain.Posts.post) =
  Camavel.Gate.allow_if
    (Ids.User_id.equal principal.user_id post.author_id)
    ~reason:"Only the post author can upload attachments to this post."

let download ~(principal : Principal.t option) ~active_team (subj : subject) =
  match principal with
  | None ->
      Camavel.Gate.deny "Authentication is required to download attachments."
  | Some p -> (
      match subj.visibility with
      | Private ->
          Camavel.Gate.allow_if
            (is_owner_or_uploader p.user_id ~post_author_id:subj.post_author_id
               ~uploaded_by:subj.uploaded_by)
            ~reason:
              "Only the post author or uploader can download a private \
               attachment."
      | Team ->
          let team_check =
            Camavel.Gate.allow_if
              (Ids.Team_slug.equal active_team subj.post_team_slug)
              ~reason:"Attachments are scoped to their workspace team."
          in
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
          Camavel.Gate.all [ team_check; draft_or_owner_check ])

let delete ~(principal : Principal.t) (subj : subject) =
  Camavel.Gate.allow_if
    (is_owner_or_uploader principal.user_id ~post_author_id:subj.post_author_id
       ~uploaded_by:subj.uploaded_by)
    ~reason:"Only the post author or uploader can delete this attachment."

let can_upload (principal : Principal.t) (post : Domain.Posts.post) =
  Camavel.Gate.allow_if
    (Post_policy.can_edit principal post)
    ~reason:"Only the post author can upload attachments to this post."

let can_view_list ~principal_team_slug (principal : Principal.t)
    (post : Domain.Posts.post) =
  let post_team = Domain.Team_slug.to_string post.team_slug in
  Camavel.Gate.allow_if
    (String.equal principal_team_slug post_team
    || Ids.User_id.equal principal.user_id post.author_id)
    ~reason:"Attachments are scoped to their workspace team."

let can_download ~principal_team_slug (principal : Principal.t)
    (post : Domain.Posts.post) ~visibility ~uploaded_by =
  let owner_or_uploader =
    is_owner_or_uploader principal.user_id ~post_author_id:post.author_id
      ~uploaded_by
  in
  match visibility with
  | Private ->
      Camavel.Gate.allow_if owner_or_uploader
        ~reason:
          "Only the post author or uploader can download a private attachment."
  | Team ->
      let post_team = Domain.Team_slug.to_string post.team_slug in
      Camavel.Gate.allow_if
        (String.equal principal_team_slug post_team || owner_or_uploader)
        ~reason:"Attachments are scoped to their workspace team."

let can_delete (principal : Principal.t) (post : Domain.Posts.post) ~uploaded_by
    =
  Camavel.Gate.allow_if
    (is_owner_or_uploader principal.user_id ~post_author_id:post.author_id
       ~uploaded_by)
    ~reason:"Only the post author or uploader can delete this attachment."
