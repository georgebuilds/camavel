(* MIT License. Applicative JSON and HTML form request validator for 3-state Patch post updates. *)

val max_body_bytes : int

val validate_contract_input :
  Starter_shared.Posts_contract.update_post_input ->
  Domain.Posts.validated_patch Camavel.Validation.t

val validate_raw :
  Camavel.Form_request.Raw_input.t ->
  Domain.Posts.validated_patch Camavel.Validation.t

val decode_request :
  Camavel_http.Request.t ->
  ( Domain.Posts.validated_patch,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Camavel.Validation.Field_errors.t ] )
  result
