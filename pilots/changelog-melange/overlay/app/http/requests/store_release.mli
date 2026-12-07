val max_body_bytes : int

val validate_raw :
  Camavel.Form_request.Raw_input.t ->
  Changelog_shared.Releases_contract.create_release_input Camavel.Validation.t

val decode_request :
  Camavel_http.Request.t ->
  ( Changelog_shared.Releases_contract.create_release_input,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Camavel.Validation.Field_errors.t ] )
  result
