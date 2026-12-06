(* MIT License. Applicative JSON and HTML form request validator for creating a post. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request

let max_body_bytes = 65_536

let validate_raw (raw : Fr.Raw_input.t) : Domain.Posts.create_input V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ title =
    let>= raw_opt = Fr.Raw_input.field_opt raw "title" in
    Domain.Posts.Post_title.validate ~field:"title" raw_opt
  and+ slug =
    let>= raw_opt = Fr.Raw_input.field_opt raw "slug" in
    Domain.Posts.Post_slug.validate ~field:"slug" raw_opt
  and+ subtitle =
    let>= raw_opt = Fr.Raw_input.field_opt raw "subtitle" in
    Domain.Posts.Post_subtitle.validate_optional ~field:"subtitle" raw_opt
  and+ body =
    let>= raw_opt = Fr.Raw_input.field_opt raw "body" in
    Domain.Posts.Post_body.validate ~field:"body" raw_opt
  and+ publish_now = Fr.Raw_input.bool_field raw ~default:false "publish_now" in
  { Domain.Posts.title; slug; subtitle; body; publish_now }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
