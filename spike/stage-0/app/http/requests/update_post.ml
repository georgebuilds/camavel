module Validation = Domain.Validation
module Field_errors = Validation.Field_errors

let field_errors_of_decode_errors (errs : Framework.Contract_yojson.decode_error list) =
  List.fold_left
    (fun acc (e : Framework.Contract_yojson.decode_error) ->
      let key =
        match e.path with
        | [] -> "_body"
        | segs -> String.concat "." segs
      in
      Field_errors.add key e.message acc)
    Field_errors.empty errs

let validate_required_patch ~field ~parse (p : string Shared.Patch.t) :
    'a Shared.Patch.t Validation.t =
  match p with
  | Shared.Patch.Keep -> Validation.ok Shared.Patch.Keep
  | Shared.Patch.Clear ->
      Validation.error field (Printf.sprintf "%s is required and cannot be cleared." (String.capitalize_ascii field))
  | Shared.Patch.Set raw -> (
      match parse raw with
      | Ok v -> Validation.ok (Shared.Patch.Set v)
      | Error msg -> Validation.error field msg)

let validate_optional_patch ~field ~parse (p : string Shared.Patch.t) :
    'a Shared.Patch.t Validation.t =
  match p with
  | Shared.Patch.Keep -> Validation.ok Shared.Patch.Keep
  | Shared.Patch.Clear -> Validation.ok Shared.Patch.Clear
  | Shared.Patch.Set raw -> (
      match parse raw with
      | Ok v -> Validation.ok (Shared.Patch.Set v)
      | Error msg -> Validation.error field msg)

let decode_and_validate json =
  match Framework.Contract_yojson.decode Shared.Posts_contract.update_post_input json with
  | Error decode_errs -> Error (field_errors_of_decode_errors decode_errs)
  | Ok input ->
      let open Validation.Syntax in
      let+ title =
        validate_required_patch ~field:"title" ~parse:Domain.Posts.Post_title.of_string
          input.title
      and+ subtitle =
        validate_optional_patch ~field:"subtitle" ~parse:Domain.Posts.Post_subtitle.of_string
          input.subtitle
      and+ body =
        validate_required_patch ~field:"body" ~parse:Domain.Posts.Post_body.of_string
          input.body
      in
      {
        Domain.Posts.title;
        subtitle;
        body;
        expected_version = input.version;
      }
