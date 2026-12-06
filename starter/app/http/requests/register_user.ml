(* MIT License. Applicative registration request validator producing abstract domain types. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request

type t = { email : Domain.Email.t; password : Domain.Password_plain.t }

let max_body_bytes = 16_384

let validate_raw (raw : Fr.Raw_input.t) : t V.t =
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ email =
    let>= raw_opt = Fr.Raw_input.field_opt raw "email" in
    Domain.Email.validate ~field:"email" raw_opt
  and+ password =
    let>= pw_opt, conf_opt =
      let+ pw_opt = Fr.Raw_input.field_opt raw "password"
      and+ conf_opt = Fr.Raw_input.field_opt raw "password_confirmation" in
      (pw_opt, conf_opt)
    in
    Domain.Password_plain.validate_confirmed ~field:"password"
      ~confirmation_field:"password_confirmation" ~password:pw_opt
      ~confirmation:conf_opt ()
  in
  { email; password }

let decode_request req =
  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw
