type t = (string * string) list

let empty = []
let of_list xs = xs
let to_list t = t

let same_name a b =
  String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

let get t name =
  List.find_map (fun (k, v) -> if same_name k name then Some v else None) t

let get_all t name =
  List.filter_map (fun (k, v) -> if same_name k name then Some v else None) t

let remove t name = List.filter (fun (k, _) -> not (same_name k name)) t
let set t name value = remove t name @ [ (name, value) ]
let add t name value = t @ [ (name, value) ]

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
