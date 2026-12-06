type t = (string * string) list

let is_tchar = function
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`'
  | '|' | '~'
  | '0' .. '9'
  | 'A' .. 'Z'
  | 'a' .. 'z' ->
      true
  | _ -> false

let validate_name name =
  let len = String.length name in
  if len = 0 then
    invalid_arg "Camavel_http.Headers: header name cannot be empty";
  for i = 0 to len - 1 do
    if not (is_tchar name.[i]) then
      invalid_arg
        (Printf.sprintf "Camavel_http.Headers: invalid header name %S" name)
  done

let validate_value value =
  let len = String.length value in
  for i = 0 to len - 1 do
    let c = Char.code value.[i] in
    if c = 0x00 || c = 0x0d || c = 0x0a || c = 0x7f || (c < 0x20 && c <> 0x09)
    then
      invalid_arg
        "Camavel_http.Headers: invalid control character in header value"
  done

let validate_pair (k, v) =
  validate_name k;
  validate_value v

let empty = []

let of_list xs =
  List.iter validate_pair xs;
  xs

let to_list t = t

let same_name a b =
  String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

let get t name =
  List.find_map (fun (k, v) -> if same_name k name then Some v else None) t

let get_all t name =
  List.filter_map (fun (k, v) -> if same_name k name then Some v else None) t

let remove t name = List.filter (fun (k, _) -> not (same_name k name)) t

let set t name value =
  validate_name name;
  validate_value value;
  remove t name @ [ (name, value) ]

let add t name value =
  validate_name name;
  validate_value value;
  t @ [ (name, value) ]

let add_vary t token =
  let tok = String.trim token in
  if tok = "" then t
  else
    let existing =
      get_all t "Vary"
      |> List.concat_map (fun v -> String.split_on_char ',' v)
      |> List.map String.trim
      |> List.filter (fun s -> s <> "")
    in
    let already =
      List.exists
        (fun s ->
          String.equal (String.lowercase_ascii s) (String.lowercase_ascii tok))
        existing
    in
    let updated = if already then existing else existing @ [ tok ] in
    set t "Vary" (String.concat ", " updated)
