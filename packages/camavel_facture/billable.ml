(* MIT License. Dual User and Organization billable owner identifiers. *)

type owner =
  | User of Camavel_shared.Ids.User_id.t
  | Org of { kind : string; id : string }

let is_valid_kind s =
  let len = String.length s in
  if len = 0 || len > 64 then false
  else if String.equal s "user" then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      match String.unsafe_get s i with
      | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> ()
      | _ -> ok := false
    done;
    !ok

let is_valid_id s =
  let len = String.length s in
  if len = 0 || len > 255 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let code = Char.code (String.unsafe_get s i) in
      if code <= 0x20 || code >= 0x7f then ok := false
    done;
    !ok

let user uid = User uid

let org ?(kind = "organization") id =
  if not (is_valid_kind kind) then
    Error
      (Printf.sprintf
         "Invalid billable org kind '%s': expected 1..64 lowercase ASCII slug \
          characters distinct from 'user'"
         kind)
  else if not (is_valid_id id) then
    Error
      "Invalid billable org id: expected 1..255 printable ASCII characters \
       without whitespace"
  else Ok (Org { kind; id })

let org_exn ?kind id =
  match org ?kind id with Ok o -> o | Error msg -> invalid_arg msg

let of_principal (p : Camavel_http.Session.Principal.t) = User p.user_id

let of_verified_principal (vp : Camavel_http.Session.Verified_principal.t) =
  User (Camavel_http.Session.Verified_principal.user_id vp)

let owner_kind = function User _ -> "user" | Org { kind; _ } -> kind

let owner_id = function
  | User uid -> Camavel_shared.Ids.User_id.to_string uid
  | Org { id; _ } -> id

let user_id_opt = function User uid -> Some uid | Org _ -> None

let of_columns ~owner_kind ~owner_id =
  if String.equal owner_kind "user" then
    match Camavel_shared.Ids.User_id.of_string owner_id with
    | Ok uid -> Ok (User uid)
    | Error msg -> Error msg
  else org ~kind:owner_kind owner_id

let equal a b =
  match (a, b) with
  | User x, User y -> Camavel_shared.Ids.User_id.equal x y
  | Org a, Org b -> String.equal a.kind b.kind && String.equal a.id b.id
  | User _, Org _ | Org _, User _ -> false

let compare a b =
  match String.compare (owner_kind a) (owner_kind b) with
  | 0 -> String.compare (owner_id a) (owner_id b)
  | c -> c

let pp fmt o = Format.fprintf fmt "%s:%s" (owner_kind o) (owner_id o)
