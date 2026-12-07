(* MIT License. Applicative request validator for Helpdesk ticket creation. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request
module Tickets_contract = Helpdesk_shared.Tickets_contract

let max_body_bytes = 65_536

let validate_rfc3339_utc ~field raw =
  let trimmed = String.trim raw in
  match Ptime.of_rfc3339 ~strict:true trimmed with
  | Ok _ -> V.ok trimmed
  | Error _ ->
      V.error field
        "SLA due timestamp must be a valid RFC 3339 UTC string (for example \
         2026-12-31T23:59:59Z)."

let validate_raw (raw : Fr.Raw_input.t) :
    Tickets_contract.create_ticket_input V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ subject =
    let>= raw_opt = Fr.Raw_input.field_opt raw "subject" in
    let>= trimmed = V.trimmed_non_empty ~field:"subject" raw_opt in
    let>= min_ok = V.min_chars ~field:"subject" ~min:4 trimmed in
    V.max_chars ~field:"subject" ~max:160 min_ok
  and+ description =
    let>= raw_opt = Fr.Raw_input.field_opt raw "description" in
    let>= trimmed = V.trimmed_non_empty ~field:"description" raw_opt in
    V.max_chars ~field:"description" ~max:20000 trimmed
  and+ priority =
    let>= raw_opt = Fr.Raw_input.field_opt raw "priority" in
    match raw_opt with
    | None -> V.ok Tickets_contract.Normal
    | Some s ->
        V.of_result ~field:"priority" (Tickets_contract.priority_of_string s)
  and+ sla_due_at =
    let>= raw_opt = Fr.Raw_input.field_opt raw "sla_due_at" in
    let>= trimmed = V.trimmed_non_empty ~field:"sla_due_at" raw_opt in
    validate_rfc3339_utc ~field:"sla_due_at" trimmed
  in
  { Tickets_contract.subject; description; priority; sla_due_at }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
