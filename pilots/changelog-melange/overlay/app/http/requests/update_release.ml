(* MIT License. Applicative 3-state Patch.t validator for changelog release updates. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request
module Patch = Camavel_shared.Patch
module Releases_contract = Changelog_shared.Releases_contract

let max_body_bytes = 65_536

let parse_title raw =
  let trimmed = String.trim raw in
  match V.utf8_char_count trimmed with
  | Error `Invalid_utf8 -> Error "Title must be valid UTF-8."
  | Ok n when n < 3 -> Error "Title must be at least 3 characters."
  | Ok n when n > 160 -> Error "Title must be at most 160 characters."
  | Ok _ -> Ok trimmed

let parse_highlights raw =
  let trimmed = String.trim raw in
  match V.utf8_char_count trimmed with
  | Error `Invalid_utf8 -> Error "Highlights must be valid UTF-8."
  | Ok 0 -> Error "Highlights are required."
  | Ok n when n > 20000 -> Error "Highlights must be at most 20000 characters."
  | Ok _ -> Ok trimmed

let parse_breaking raw =
  let trimmed = String.trim raw in
  match V.utf8_char_count trimmed with
  | Error `Invalid_utf8 -> Error "Breaking notes must be valid UTF-8."
  | Ok n when n > 8000 ->
      Error "Breaking notes must be at most 8000 characters."
  | Ok _ -> Ok trimmed

let validate_contract_input (input : Releases_contract.update_release_input) :
    Releases_contract.update_release_input V.t =
  let open V.Syntax in
  let+ title =
    V.patch_required_field ~field:"title" ~parse:parse_title input.title
  and+ highlights_md =
    V.patch_required_field ~field:"highlights_md" ~parse:parse_highlights
      input.highlights_md
  and+ breaking_notes =
    V.patch_field ~field:"breaking_notes" ~parse:parse_breaking
      input.breaking_notes
  and+ state =
    match input.state with
    | Patch.Clear -> V.error "state" "Release state cannot be cleared."
    | Patch.Keep -> V.ok Patch.Keep
    | Patch.Set s -> V.ok (Patch.Set s)
  and+ version =
    let v = Camavel_shared.Ids.Int32_count.to_int32 input.version in
    if v >= 1l then V.ok input.version
    else V.error "version" "Version must be a positive integer."
  in
  { Releases_contract.title; highlights_md; breaking_notes; state; version }

let validate_raw_json_or_form req =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  Fr.validate_raw ~max_bytes:max_body_bytes req (fun raw ->
      let+ title =
        let>= p = Fr.Raw_input.patch_string_field raw "title" in
        V.patch_required_field ~field:"title" ~parse:parse_title p
      and+ highlights_md =
        let>= p = Fr.Raw_input.patch_string_field raw "highlights_md" in
        V.patch_required_field ~field:"highlights_md" ~parse:parse_highlights p
      and+ breaking_notes =
        let>= p = Fr.Raw_input.patch_string_field raw "breaking_notes" in
        V.patch_field ~field:"breaking_notes" ~parse:parse_breaking p
      and+ state =
        let>= p = Fr.Raw_input.patch_string_field raw "state" in
        V.patch_required_field ~field:"state"
          ~parse:Releases_contract.release_state_of_string p
      and+ version = Fr.Raw_input.int32_count_field raw "version" in
      { Releases_contract.title; highlights_md; breaking_notes; state; version })

let is_json_content_type req =
  match Camavel_http.Request.header req "Content-Type" with
  | Some ct ->
      String.starts_with ~prefix:"application/json"
        (String.lowercase_ascii (String.trim ct))
  | None -> false

let decode_request req =
  if is_json_content_type req then
    match
      Fr.validate_contract ~max_bytes:max_body_bytes
        Releases_contract.update_release_input validate_contract_input req
    with
    | Ok _ as ok -> ok
    | Error (`Payload_too_large _) as e -> e
    | Error (`Unsupported_media_type _) as e -> e
    | Error (`Invalid _) -> validate_raw_json_or_form req
  else validate_raw_json_or_form req
