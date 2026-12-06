type decode_error = {
  path : string list;
  message : string;
}

let err rev_path message = Error [ { path = List.rev rev_path; message } ]

let is_iso_date s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then
    false
  else
    let digits i n =
      let ok = ref true in
      for k = i to i + n - 1 do
        match s.[k] with
        | '0' .. '9' -> ()
        | _ -> ok := false
      done;
      !ok
    in
    if not (digits 0 4 && digits 5 2 && digits 8 2) then
      false
    else
      let y = int_of_string (String.sub s 0 4) in
      let m = int_of_string (String.sub s 5 2) in
      let d = int_of_string (String.sub s 8 2) in
      match Ptime.of_date (y, m, d) with
      | Some _ -> true
      | None -> false

let is_rfc3339_utc s =
  let len = String.length s in
  if len < 20 || s.[len - 1] <> 'Z' then
    false
  else
    match Ptime.of_rfc3339 s with
    | Ok (_, Some 0, _) -> true
    | _ -> false

let rec encode : type a. a Shared.Contract.t -> a -> Yojson.Safe.t =
 fun contract value ->
  match contract with
  | Shared.Contract.String -> `String value
  | Shared.Contract.Bool -> `Bool value
  | Shared.Contract.Int32_count ->
      let n = Shared.Ids.Int32_count.to_int32 value in
      `Intlit (Int32.to_string n)
  | Shared.Contract.Int64_bigint ->
      `Assoc [ "$bigint", `String (Int64.to_string value) ]
  | Shared.Contract.Iso_date -> `String value
  | Shared.Contract.Rfc3339_utc -> `String value
  | Shared.Contract.Id { to_string; _ } -> `String (to_string value)
  | Shared.Contract.Option inner -> (
      match value with
      | None -> `Null
      | Some v -> encode inner v)
  | Shared.Contract.Patch inner -> (
      match value with
      | Shared.Patch.Keep -> `Null
      | Shared.Patch.Clear -> `Null
      | Shared.Patch.Set v -> encode inner v)
  | Shared.Contract.List inner -> `List (List.map (encode inner) value)
  | Shared.Contract.Object { fields; _ } ->
      `Assoc (encode_obj fields value)
  | Shared.Contract.Variant { discriminator; cases; _ } ->
      encode_variant discriminator cases value

and encode_obj : type obj ctor. (obj, ctor) Shared.Contract.obj -> obj -> (string * Yojson.Safe.t) list =
 fun fields value ->
  match fields with
  | Shared.Contract.Done _ -> []
  | Shared.Contract.Field { name; codec; get; rest } ->
      let prev = encode_obj rest value in
      prev @ [ name, encode codec (get value) ]
  | Shared.Contract.Patch_field { name; codec; get; rest } -> (
      let prev = encode_obj rest value in
      match get value with
      | Shared.Patch.Keep -> prev
      | Shared.Patch.Clear -> prev @ [ name, `Null ]
      | Shared.Patch.Set v -> prev @ [ name, encode codec v ])

and encode_variant :
    type a. string -> a Shared.Contract.variant_case list -> a -> Yojson.Safe.t =
 fun discriminator cases value ->
  let rec loop = function
    | [] -> failwith "Contract_yojson.encode_variant: non-exhaustive variant projection"
    | Shared.Contract.Case { tag; fields; project; _ } :: tl -> (
        match project value with
        | None -> loop tl
        | Some payload ->
            let encoded_fields = encode_obj fields payload in
            `Assoc ((discriminator, `String tag) :: encoded_fields))
  in
  loop cases

let parse_int32_json rev_path = function
  | `Int n ->
      if n < Int32.to_int Int32.min_int || n > Int32.to_int Int32.max_int then
        err rev_path "Integer out of 32-bit signed range"
      else
        Shared.Ids.Int32_count.of_int32 (Int32.of_int n)
        |> Result.map_error (fun m -> [ { path = List.rev rev_path; message = m } ])
  | `Intlit s -> (
      match Int32.of_string_opt s with
      | None -> err rev_path "Integer out of 32-bit signed range"
      | Some n ->
          Shared.Ids.Int32_count.of_int32 n
          |> Result.map_error (fun m -> [ { path = List.rev rev_path; message = m } ]))
  | _ -> err rev_path "Expected 32-bit integer"

let parse_int64_bigint rev_path = function
  | `Assoc [ ("$bigint", `String s) ] | `String s -> (
      match Int64.of_string_opt s with
      | Some n -> Ok n
      | None -> err rev_path "Invalid 64-bit integer string")
  | _ -> err rev_path "Expected {\"$bigint\": \"...\"} or 64-bit integer string"

let rec decode_at :
    type a. string list -> a Shared.Contract.t -> Yojson.Safe.t -> (a, decode_error list) result =
 fun rev_path contract json ->
  match contract with
  | Shared.Contract.String -> (
      match json with
      | `String s -> Ok s
      | _ -> err rev_path "Expected string")
  | Shared.Contract.Bool -> (
      match json with
      | `Bool b -> Ok b
      | _ -> err rev_path "Expected boolean")
  | Shared.Contract.Int32_count -> parse_int32_json rev_path json
  | Shared.Contract.Int64_bigint -> parse_int64_bigint rev_path json
  | Shared.Contract.Iso_date -> (
      match json with
      | `String s when is_iso_date s -> Ok s
      | `String _ -> err rev_path "Expected ISO-8601 date YYYY-MM-DD"
      | _ -> err rev_path "Expected ISO-8601 date string")
  | Shared.Contract.Rfc3339_utc -> (
      match json with
      | `String s when is_rfc3339_utc s -> Ok s
      | `String _ -> err rev_path "Expected RFC 3339 UTC timestamp ending in Z"
      | _ -> err rev_path "Expected RFC 3339 UTC string")
  | Shared.Contract.Id { of_string; _ } -> (
      match json with
      | `String s -> (
          match of_string s with
          | Ok id -> Ok id
          | Error msg -> err rev_path msg)
      | _ -> err rev_path "Expected string identifier")
  | Shared.Contract.Option inner -> (
      match json with
      | `Null -> Ok None
      | other -> Result.map Option.some (decode_at rev_path inner other))
  | Shared.Contract.Patch inner -> (
      match json with
      | `Null -> Ok Shared.Patch.Clear
      | other -> Result.map (fun v -> Shared.Patch.Set v) (decode_at rev_path inner other))
  | Shared.Contract.List inner -> (
      match json with
      | `List items ->
          let rec loop idx acc errs = function
            | [] ->
                if errs = [] then Ok (List.rev acc)
                else Error (List.rev errs)
            | item :: rest -> (
                let seg = string_of_int idx in
                match decode_at (seg :: rev_path) inner item with
                | Ok v -> loop (idx + 1) (v :: acc) errs rest
                | Error item_errs ->
                    loop (idx + 1) acc (List.rev_append item_errs errs) rest)
          in
          loop 0 [] [] items
      | _ -> err rev_path "Expected JSON array")
  | Shared.Contract.Object { fields; _ } -> (
      match json with
      | `Assoc kvs -> decode_obj rev_path kvs fields
      | _ -> err rev_path "Expected JSON object")
  | Shared.Contract.Variant { discriminator; cases; _ } -> (
      match json with
      | `Assoc kvs -> (
          match List.assoc_opt discriminator kvs with
          | None -> err (discriminator :: rev_path) "Missing variant discriminator"
          | Some (`String tag) -> decode_variant rev_path discriminator tag kvs cases
          | Some _ -> err (discriminator :: rev_path) "Expected string discriminator")
      | _ -> err rev_path "Expected JSON object for tagged variant")

and decode_obj :
    type obj ctor.
    string list ->
    (string * Yojson.Safe.t) list ->
    (obj, ctor) Shared.Contract.obj ->
    (ctor, decode_error list) result =
 fun rev_path kvs fields ->
  match fields with
  | Shared.Contract.Done ctor -> Ok ctor
  | Shared.Contract.Field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path kvs rest in
      let field_json =
        match List.assoc_opt name kvs with
        | Some v -> Some v
        | None -> (
            match codec with
            | Shared.Contract.Option _ -> Some `Null
            | _ -> None)
      in
      let field_res =
        match field_json with
        | Some v -> decode_at (name :: rev_path) codec v
        | None -> err (name :: rev_path) "Missing required field"
      in
      match rest_res, field_res with
      | Ok fn, Ok v -> Ok (fn v)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e1, Ok _ -> Error e1
      | Ok _, Error e2 -> Error e2)
  | Shared.Contract.Patch_field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path kvs rest in
      let patch_res =
        match List.assoc_opt name kvs with
        | None -> Ok Shared.Patch.Keep
        | Some `Null -> Ok Shared.Patch.Clear
        | Some v ->
            Result.map
              (fun parsed -> Shared.Patch.Set parsed)
              (decode_at (name :: rev_path) codec v)
      in
      match rest_res, patch_res with
      | Ok fn, Ok p -> Ok (fn p)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e1, Ok _ -> Error e1
      | Ok _, Error e2 -> Error e2)

and decode_variant :
    type a.
    string list ->
    string ->
    string ->
    (string * Yojson.Safe.t) list ->
    a Shared.Contract.variant_case list ->
    (a, decode_error list) result =
 fun rev_path discriminator tag kvs cases ->
  let rec find_case = function
    | [] ->
        err (discriminator :: rev_path) ("Unknown variant tag: " ^ tag)
    | Shared.Contract.Case { tag = c_tag; fields; inject; _ } :: tl ->
        if String.equal c_tag tag then
          Result.map inject (decode_obj rev_path kvs fields)
        else
          find_case tl
  in
  find_case cases

let decode contract json = decode_at [] contract json
