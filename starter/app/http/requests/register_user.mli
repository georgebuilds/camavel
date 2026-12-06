(* MIT License. Applicative registration request validator producing abstract domain types. *)

type t = { email : Domain.Email.t; password : Domain.Password_plain.t }

val max_body_bytes : int
val validate_raw : Camavel.Form_request.Raw_input.t -> t Camavel.Validation.t

val decode_request :
  Camavel_http.Request.t ->
  ( t,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Camavel.Validation.Field_errors.t ] )
  result
