(* MIT License. Applicative JSON and HTML form decoders for starter auth requests. *)

module Fe = Camavel_http.Field_errors

type register_input = {
  email : string;
  password : string;
  password_confirmation : string;
}

type login_input = {
  email : string;
  password : string;
  remember_me : bool;
  intended : string option;
}

type forgot_password_input = { email : string }

type reset_password_input = {
  token : string;
  password : string;
  password_confirmation : string;
}

let form_str fields key =
  match List.assoc_opt key fields with Some (v :: _) -> v | _ -> ""

let form_opt fields key =
  match List.assoc_opt key fields with
  | Some (v :: _) when String.trim v <> "" -> Some v
  | _ -> None

let form_bool fields key =
  match
    Option.map
      (fun s -> String.lowercase_ascii (String.trim s))
      (form_opt fields key)
  with
  | Some ("true" | "1" | "on" | "yes") -> true
  | _ -> false

let json_str kvs key =
  match List.assoc_opt key kvs with
  | Some (`String s) -> Ok s
  | Some `Null | None -> Ok ""
  | Some _ -> Error (Fe.singleton key "Expected a string value.")

let json_opt_str kvs key =
  match List.assoc_opt key kvs with
  | Some (`String s) when String.trim s <> "" -> Ok (Some s)
  | Some (`String _) | Some `Null | None -> Ok None
  | Some _ -> Error (Fe.singleton key "Expected a string value.")

let json_bool kvs key =
  match List.assoc_opt key kvs with
  | Some (`Bool b) -> Ok b
  | Some `Null | None -> Ok false
  | Some (`String s) -> (
      match String.lowercase_ascii (String.trim s) with
      | "true" | "1" | "on" | "yes" -> Ok true
      | "false" | "0" | "off" | "no" | "" -> Ok false
      | _ -> Error (Fe.singleton key "Expected a boolean value."))
  | Some _ -> Error (Fe.singleton key "Expected a boolean value.")

let decode_register_json = function
  | `Assoc kvs ->
      let open Camavel.Validation.Syntax in
      let+ email = json_str kvs "email"
      and+ password = json_str kvs "password"
      and+ password_confirmation = json_str kvs "password_confirmation" in
      { email; password; password_confirmation }
  | _ -> Error (Fe.singleton "_root" "Expected a JSON object.")

let decode_register_form fields =
  {
    email = form_str fields "email";
    password = form_str fields "password";
    password_confirmation = form_str fields "password_confirmation";
  }

let decode_login_json = function
  | `Assoc kvs ->
      let open Camavel.Validation.Syntax in
      let+ email = json_str kvs "email"
      and+ password = json_str kvs "password"
      and+ remember_me = json_bool kvs "remember_me"
      and+ intended = json_opt_str kvs "intended" in
      { email; password; remember_me; intended }
  | _ -> Error (Fe.singleton "_root" "Expected a JSON object.")

let decode_login_form fields =
  {
    email = form_str fields "email";
    password = form_str fields "password";
    remember_me = form_bool fields "remember_me";
    intended = form_opt fields "intended";
  }

let decode_forgot_password_json = function
  | `Assoc kvs ->
      let open Camavel.Validation.Syntax in
      let+ email = json_str kvs "email" in
      { email }
  | _ -> Error (Fe.singleton "_root" "Expected a JSON object.")

let decode_forgot_password_form fields = { email = form_str fields "email" }

let decode_reset_password_json = function
  | `Assoc kvs ->
      let open Camavel.Validation.Syntax in
      let+ token = json_str kvs "token"
      and+ password = json_str kvs "password"
      and+ password_confirmation = json_str kvs "password_confirmation" in
      { token; password; password_confirmation }
  | _ -> Error (Fe.singleton "_root" "Expected a JSON object.")

let decode_reset_password_form fields =
  {
    token = form_str fields "token";
    password = form_str fields "password";
    password_confirmation = form_str fields "password_confirmation";
  }
