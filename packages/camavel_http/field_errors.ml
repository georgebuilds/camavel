module String_map = Map.Make (String)

type t = string list String_map.t

let empty = String_map.empty
let singleton field msg = String_map.singleton field [ msg ]
let is_empty = String_map.is_empty
let field_count = String_map.cardinal

let error_count t =
  String_map.fold (fun _ msgs acc -> acc + List.length msgs) t 0

let get field t =
  match String_map.find_opt field t with Some msgs -> msgs | None -> []

let for_field = get
let first field t = match get field t with msg :: _ -> Some msg | [] -> None

let add field msg t =
  String_map.update field
    (function
      | Some existing -> Some (existing @ [ msg ]) | None -> Some [ msg ])
    t

let add_all field msgs t =
  match msgs with
  | [] -> t
  | _ ->
      String_map.update field
        (function Some existing -> Some (existing @ msgs) | None -> Some msgs)
        t

let merge a b = String_map.union (fun _ left right -> Some (left @ right)) a b

let prefix p t =
  if p = "" then t
  else
    let sep = if String.ends_with ~suffix:"." p then "" else "." in
    String_map.fold
      (fun k msgs acc ->
        let key = if k = "" then p else p ^ sep ^ k in
        add_all key msgs acc)
      t empty

let to_assoc t = String_map.bindings t

let of_assoc pairs =
  List.fold_left (fun acc (k, msgs) -> add_all k msgs acc) empty pairs

let to_yojson t =
  `Assoc
    (List.map
       (fun (k, msgs) -> (k, `List (List.map (fun m -> `String m) msgs)))
       (to_assoc t))

let of_yojson = function
  | `Assoc fields ->
      let rec loop acc = function
        | [] -> Ok acc
        | (k, `List items) :: rest -> (
            let rec parse_msgs msgs = function
              | [] -> Ok (List.rev msgs)
              | `String s :: tl -> parse_msgs (s :: msgs) tl
              | _ :: _ ->
                  Error
                    (Printf.sprintf
                       "Field_errors.of_yojson: field %S contains non-string \
                        error message"
                       k)
            in
            match parse_msgs [] items with
            | Ok msgs -> loop (add_all k msgs acc) rest
            | Error _ as err -> err)
        | (k, _) :: _ ->
            Error
              (Printf.sprintf
                 "Field_errors.of_yojson: field %S must map to a JSON array of \
                  strings"
                 k)
      in
      loop empty fields
  | _ -> Error "Field_errors.of_yojson: expected a JSON object"

let equal a b = String_map.equal (List.equal String.equal) a b

let pp fmt t =
  Format.fprintf fmt "@[{";
  let first_item = ref true in
  String_map.iter
    (fun k msgs ->
      if not !first_item then Format.fprintf fmt ";@ ";
      first_item := false;
      Format.fprintf fmt "%S: [%a]" k
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.fprintf f "; ")
           (fun f s -> Format.fprintf f "%S" s))
        msgs)
    t;
  Format.fprintf fmt "}@]"
