(* MIT License. Validated RFC 5322 email address smart constructor. *)

type raw = { name : string option; email : string }
type t = raw

let is_atext = function
  | 'A' .. 'Z'
  | 'a' .. 'z'
  | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '/' | '=' | '?' | '^'
  | '_' | '`' | '{' | '|' | '}' | '~' ->
      true
  | _ -> false

let valid_local_part s =
  let len = String.length s in
  if len < 1 || len > 64 then false
  else if s.[0] = '.' || s.[len - 1] = '.' then false
  else
    let rec loop prev_dot i =
      if i >= len then true
      else
        let c = s.[i] in
        if c = '.' then if prev_dot then false else loop true (i + 1)
        else if is_atext c then loop false (i + 1)
        else false
    in
    loop false 0

let is_domain_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' -> true
  | _ -> false

let valid_domain_label s =
  let len = String.length s in
  if len < 1 || len > 63 then false
  else if s.[0] = '-' || s.[len - 1] = '-' then false
  else
    let rec loop i =
      if i >= len then true
      else if is_domain_char s.[i] then loop (i + 1)
      else false
    in
    loop 0

let valid_domain_part s =
  let len = String.length s in
  if len < 1 || len > 253 then false
  else
    let labels = String.split_on_char '.' s in
    match labels with
    | [] | [ _ ] -> false
    | _ -> List.for_all valid_domain_label labels

let has_forbidden_email_byte s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let code = Char.code s.[i] in
      if code <= 0x20 || code >= 0x7f then true else loop (i + 1)
  in
  loop 0

let validate_email email =
  let len = String.length email in
  if len < 3 || len > 254 || has_forbidden_email_byte email then
    Error (`Invalid_recipient email)
  else
    match String.split_on_char '@' email with
    | [ local; domain ] when valid_local_part local && valid_domain_part domain
      ->
        Ok email
    | _ -> Error (`Invalid_recipient email)

let trim_spaces s =
  let len = String.length s in
  let i = ref 0 in
  while !i < len && s.[!i] = ' ' do
    incr i
  done;
  let j = ref (len - 1) in
  while !j >= !i && s.[!j] = ' ' do
    decr j
  done;
  if !i > !j then "" else String.sub s !i (!j - !i + 1)

let validate_name = function
  | None -> Ok None
  | Some raw_name ->
      if Mail_header.contains_forbidden_ctl ~allow_htab:false raw_name then
        Error (`Invalid_recipient raw_name)
      else
        let trimmed = trim_spaces raw_name in
        if trimmed = "" then Ok None
        else if String.length trimmed > 255 then
          Error (`Invalid_recipient raw_name)
        else Ok (Some trimmed)

let make ?name email =
  match (validate_name name, validate_email email) with
  | Ok valid_name, Ok valid_email ->
      Ok { name = valid_name; email = valid_email }
  | (Error _ as err), _ -> err
  | _, (Error _ as err) -> err

let of_raw (r : raw) = make ?name:r.name r.email
let to_raw (t : t) : raw = t
let email (t : t) = t.email
let name (t : t) = t.name

let escape_quoted_string s =
  let buf = Buffer.create (String.length s + 4) in
  String.iter
    (fun c ->
      match c with
      | '\\' | '"' ->
          Buffer.add_char buf '\\';
          Buffer.add_char buf c
      | _ -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let format_rfc5322 (t : t) =
  match t.name with
  | None -> t.email
  | Some n -> Printf.sprintf "\"%s\" <%s>" (escape_quoted_string n) t.email

let equal (a : t) (b : t) =
  Option.equal String.equal a.name b.name && String.equal a.email b.email

let pp fmt (t : t) = Format.pp_print_string fmt (format_rfc5322 t)

let contract : t Camavel_shared.Contract.t =
  let module W = Camavel_shared.Contract.Wire in
  Camavel_shared.Contract.custom ~name:"MailAddress"
    ~ts_declaration:"{ name?: string | null; email: string }"
    ~fixture:"{\"name\":\"Ada Lovelace\",\"email\":\"ada@example.com\"}"
    ~to_wire:(fun (t : t) ->
      W.Assoc
        [
          ("name", match t.name with Some n -> W.String n | None -> W.Null);
          ("email", W.String t.email);
        ])
    ~of_wire:(function
      | W.Assoc fields -> (
          let name_res =
            match List.assoc_opt "name" fields with
            | None | Some W.Null -> Ok None
            | Some (W.String n) -> Ok (Some n)
            | Some _ -> Error "MailAddress.name must be string or null"
          in
          let email_res =
            match List.assoc_opt "email" fields with
            | Some (W.String e) -> Ok e
            | _ -> Error "MailAddress.email must be a string"
          in
          match (name_res, email_res) with
          | Ok name, Ok email -> (
              match make ?name email with
              | Ok addr -> Ok addr
              | Error (`Invalid_recipient r) ->
                  Error (Printf.sprintf "Invalid MailAddress: %S" r))
          | Error msg, _ | _, Error msg -> Error msg)
      | _ -> Error "MailAddress must be a JSON object")
    ~equal
