(* MIT License. Applicative JSON and HTML form decoder for creating a post. *)

module V = Camavel.Validation
module Fe = Camavel_http.Field_errors

type t = {
  title : Domain.Posts.Post_title.t;
  slug : Domain.Posts.Post_slug.t;
  subtitle : Domain.Posts.Post_subtitle.t option;
  body : Domain.Posts.Post_body.t;
  publish_now : bool;
}

let validate_fields ~title_raw ~slug_raw ~subtitle_raw ~body_raw ~publish_now =
  let open V.Syntax in
  let title_v =
    V.of_result ~field:"title" (Domain.Posts.Post_title.of_string title_raw)
  in
  let slug_v =
    V.of_result ~field:"slug" (Domain.Posts.Post_slug.of_string slug_raw)
  in
  let subtitle_v =
    match subtitle_raw with
    | None -> V.ok None
    | Some raw -> (
        if String.trim raw = "" then V.ok None
        else
          match Domain.Posts.Post_subtitle.of_string raw with
          | Ok s -> V.ok (Some s)
          | Error msg -> V.error "subtitle" msg)
  in
  let body_v =
    V.of_result ~field:"body" (Domain.Posts.Post_body.of_string body_raw)
  in
  let+ title = title_v
  and+ slug = slug_v
  and+ subtitle = subtitle_v
  and+ body = body_v in
  { title; slug; subtitle; body; publish_now }

let decode_json json =
  match
    Camavel_http.Contract_yojson.decode
      Starter_shared.Posts_contract.create_post_input json
  with
  | Error errs ->
      let fe =
        List.fold_left
          (fun acc (e : Camavel_http.Contract_yojson.decode_error) ->
            let field =
              match e.path with
              | [] -> "_root"
              | parts -> String.concat "." parts
            in
            Fe.add field e.message acc)
          Fe.empty errs
      in
      Error fe
  | Ok (input : Starter_shared.Posts_contract.create_post_input) ->
      validate_fields ~title_raw:input.title ~slug_raw:input.slug
        ~subtitle_raw:input.subtitle ~body_raw:input.body
        ~publish_now:input.publish_now

let form_field fields name =
  match List.assoc_opt name fields with Some (v :: _) -> Some v | _ -> None

let decode_form fields =
  let title_raw = Option.value ~default:"" (form_field fields "title") in
  let slug_raw = Option.value ~default:"" (form_field fields "slug") in
  let subtitle_raw = form_field fields "subtitle" in
  let body_raw = Option.value ~default:"" (form_field fields "body") in
  let publish_now =
    match
      Option.map
        (fun s -> String.lowercase_ascii (String.trim s))
        (form_field fields "publish_now")
    with
    | Some ("true" | "1" | "on" | "yes") -> true
    | _ -> false
  in
  validate_fields ~title_raw ~slug_raw ~subtitle_raw ~body_raw ~publish_now
