(* MIT License. Applicative JSON and HTML form decoder for 3-state Patch post updates. *)

module V = Camavel.Validation
module Fe = Camavel_http.Field_errors
module Patch = Camavel_shared.Patch

type t = {
  title : Domain.Posts.Post_title.t Patch.t;
  subtitle : Domain.Posts.Post_subtitle.t Patch.t;
  body : Domain.Posts.Post_body.t Patch.t;
  version : int32;
}

let validate_required_patch ~field ~clear_msg ~parse = function
  | Patch.Keep -> V.ok Patch.Keep
  | Patch.Clear -> V.error field clear_msg
  | Patch.Set raw -> (
      match parse raw with
      | Ok v -> V.ok (Patch.Set v)
      | Error msg -> V.error field msg)

let validate_optional_patch ~field ~parse = function
  | Patch.Keep -> V.ok Patch.Keep
  | Patch.Clear -> V.ok Patch.Clear
  | Patch.Set raw -> (
      match parse raw with
      | Ok v -> V.ok (Patch.Set v)
      | Error msg -> V.error field msg)

let decode_json json =
  match
    Camavel_http.Contract_yojson.decode
      Starter_shared.Posts_contract.update_post_input json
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
  | Ok (input : Starter_shared.Posts_contract.update_post_input) ->
      let open V.Syntax in
      let+ title =
        validate_required_patch ~field:"title"
          ~clear_msg:"Title cannot be cleared."
          ~parse:Domain.Posts.Post_title.of_string input.title
      and+ subtitle =
        validate_optional_patch ~field:"subtitle"
          ~parse:Domain.Posts.Post_subtitle.of_string input.subtitle
      and+ body =
        validate_required_patch ~field:"body"
          ~clear_msg:"Body cannot be cleared."
          ~parse:Domain.Posts.Post_body.of_string input.body
      in
      {
        title;
        subtitle;
        body;
        version = Starter_shared.Ids.Int32_count.to_int32 input.version;
      }

let form_field fields name =
  match List.assoc_opt name fields with Some (v :: _) -> Some v | _ -> None

let decode_form fields =
  let open V.Syntax in
  let title_patch =
    match form_field fields "title" with
    | Some raw -> Patch.Set raw
    | None -> Patch.Keep
  in
  let body_patch =
    match form_field fields "body" with
    | Some raw -> Patch.Set raw
    | None -> Patch.Keep
  in
  let subtitle_patch =
    Camavel_html.Forms.parse_patch_mode
      ~mode_raw:(form_field fields "subtitle_mode")
      ~value_raw:(form_field fields "subtitle")
  in
  let version_v =
    match form_field fields "version" with
    | None -> V.error "version" "Version is required."
    | Some raw -> (
        match Int32.of_string_opt (String.trim raw) with
        | Some v when v >= 1l -> V.ok v
        | _ -> V.error "version" "Version must be a positive integer.")
  in
  let+ title =
    validate_required_patch ~field:"title" ~clear_msg:"Title cannot be cleared."
      ~parse:Domain.Posts.Post_title.of_string title_patch
  and+ subtitle =
    validate_optional_patch ~field:"subtitle"
      ~parse:Domain.Posts.Post_subtitle.of_string subtitle_patch
  and+ body =
    validate_required_patch ~field:"body" ~clear_msg:"Body cannot be cleared."
      ~parse:Domain.Posts.Post_body.of_string body_patch
  and+ version = version_v in
  { title; subtitle; body; version }
