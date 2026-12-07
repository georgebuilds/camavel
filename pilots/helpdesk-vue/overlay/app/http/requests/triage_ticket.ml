(* MIT License. Applicative 3-state Patch.t validator for Helpdesk ticket triage. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request
module Tickets_contract = Helpdesk_shared.Tickets_contract

let max_body_bytes = 65_536

let parse_resolution_summary raw =
  let trimmed = String.trim raw in
  match V.utf8_char_count trimmed with
  | Error `Invalid_utf8 -> Error "Resolution summary must be valid UTF-8."
  | Ok count when count > 4000 ->
      Error "Resolution summary must be at most 4000 characters."
  | Ok _ -> Ok trimmed

let validate_raw (raw : Fr.Raw_input.t) :
    Tickets_contract.triage_ticket_input V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ priority =
    let>= p = Fr.Raw_input.patch_string_field raw "priority" in
    V.patch_required_field ~field:"priority"
      ~parse:Tickets_contract.priority_of_string p
  and+ status =
    let>= p = Fr.Raw_input.patch_string_field raw "status" in
    V.patch_required_field ~field:"status"
      ~parse:Tickets_contract.status_of_string p
  and+ assignee_id =
    let>= p = Fr.Raw_input.patch_string_field raw "assignee_id" in
    V.patch_field ~field:"assignee_id"
      ~parse:Camavel_shared.Ids.User_id.of_string p
  and+ resolution_summary =
    let>= p = Fr.Raw_input.patch_string_field raw "resolution_summary" in
    V.patch_field ~field:"resolution_summary" ~parse:parse_resolution_summary p
  and+ version = Fr.Raw_input.int32_count_field raw "version" in
  {
    Tickets_contract.priority;
    status;
    assignee_id;
    resolution_summary;
    version;
  }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
