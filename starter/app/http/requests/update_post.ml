(* MIT License. Applicative JSON and HTML form request validator for 3-state Patch post updates. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request

let max_body_bytes = 65_536

let validate_contract_input
    (input : Starter_shared.Posts_contract.update_post_input) :
    Domain.Posts.validated_patch V.t =
  let open V.Syntax in
  let+ title =
    V.patch_required_field ~field:"title" ~parse:Domain.Posts.Post_title.parse
      input.title
  and+ slug =
    V.patch_required_field ~field:"slug" ~parse:Domain.Posts.Post_slug.parse
      input.slug
  and+ subtitle =
    Domain.Posts.Post_subtitle.validate_patch ~field:"subtitle" input.subtitle
  and+ body =
    V.patch_required_field ~field:"body" ~parse:Domain.Posts.Post_body.parse
      input.body
  and+ expected_version =
    let raw_v = Starter_shared.Ids.Int32_count.to_int32 input.version in
    if raw_v >= 1l then V.ok input.version
    else V.error "version" "Version must be a positive integer."
  in
  { Domain.Posts.title; slug; subtitle; body; expected_version }

let validate_raw (raw : Fr.Raw_input.t) : Domain.Posts.validated_patch V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ title =
    let>= p = Fr.Raw_input.patch_string_field raw "title" in
    V.patch_required_field ~field:"title" ~parse:Domain.Posts.Post_title.parse p
  and+ slug =
    let>= p = Fr.Raw_input.patch_string_field raw "slug" in
    V.patch_required_field ~field:"slug" ~parse:Domain.Posts.Post_slug.parse p
  and+ subtitle =
    let>= p = Fr.Raw_input.patch_string_field raw "subtitle" in
    Domain.Posts.Post_subtitle.validate_patch ~field:"subtitle" p
  and+ body =
    let>= p = Fr.Raw_input.patch_string_field raw "body" in
    V.patch_required_field ~field:"body" ~parse:Domain.Posts.Post_body.parse p
  and+ expected_version = Fr.Raw_input.int32_count_field raw "version" in
  { Domain.Posts.title; slug; subtitle; body; expected_version }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
