(* MIT License. Applicative request validator for creating a changelog release. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request
module Releases_contract = Changelog_shared.Releases_contract

let max_body_bytes = 65_536

let validate_raw (raw : Fr.Raw_input.t) :
    Releases_contract.create_release_input V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ channel_slug =
    let>= raw_opt = Fr.Raw_input.field_opt raw "channel_slug" in
    match raw_opt with
    | None -> V.ok "stable"
    | Some s when String.trim s = "" -> V.ok "stable"
    | Some s -> V.slug ~field:"channel_slug" ~max_len:48 s
  and+ semver_tag =
    let>= raw_opt = Fr.Raw_input.field_opt raw "semver_tag" in
    let>= trimmed = V.trimmed_non_empty ~field:"semver_tag" raw_opt in
    let>= min_ok = V.min_chars ~field:"semver_tag" ~min:2 trimmed in
    V.max_chars ~field:"semver_tag" ~max:48 min_ok
  and+ title =
    let>= raw_opt = Fr.Raw_input.field_opt raw "title" in
    let>= trimmed = V.trimmed_non_empty ~field:"title" raw_opt in
    let>= min_ok = V.min_chars ~field:"title" ~min:3 trimmed in
    V.max_chars ~field:"title" ~max:160 min_ok
  and+ highlights_md =
    let>= raw_opt = Fr.Raw_input.field_opt raw "highlights_md" in
    let>= trimmed = V.trimmed_non_empty ~field:"highlights_md" raw_opt in
    V.max_chars ~field:"highlights_md" ~max:20000 trimmed
  and+ breaking_notes =
    let>= raw_opt = Fr.Raw_input.field_opt raw "breaking_notes" in
    V.optional_trimmed ~field:"breaking_notes"
      (fun ~field s -> V.max_chars ~field ~max:8000 s)
      raw_opt
  in
  {
    Releases_contract.channel_slug;
    semver_tag;
    title;
    highlights_md;
    breaking_notes;
  }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
