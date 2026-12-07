val max_body_bytes : int

val validate_raw :
  Camavel.Form_request.Raw_input.t ->
  Helpdesk_shared.Tickets_contract.create_ticket_input Camavel.Validation.t

val decode_request :
  Camavel_http.Request.t ->
  ( Helpdesk_shared.Tickets_contract.create_ticket_input,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Camavel.Validation.Field_errors.t ] )
  result
