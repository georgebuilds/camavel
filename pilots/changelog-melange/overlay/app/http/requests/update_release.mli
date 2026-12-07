val max_body_bytes : int

val decode_request :
  Camavel_http.Request.t ->
  ( Changelog_shared.Releases_contract.update_release_input,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Camavel.Validation.Field_errors.t ] )
  result
