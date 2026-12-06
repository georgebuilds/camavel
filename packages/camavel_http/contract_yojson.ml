module Wire = Camavel_shared.Contract.Wire
module Contract = Camavel_shared.Contract

type decode_error = { path : string list; message : string }

type fixture_error = {
  contract_name : string;
  fixture : string;
  reason : string;
}

let err rev_path message = Error [ { path = List.rev rev_path; message } ]

let rec wire_to_yojson : Wire.t -> Yojson.Safe.t = function
  | Wire.Null -> `Null
  | Wire.Bool b -> `Bool b
  | Wire.Int32 n -> `Int (Int32.to_int n)
  | Wire.Int64_bigint n -> `Assoc [ ("$bigint", `String (Int64.to_string n)) ]
  | Wire.String s -> `String s
  | Wire.Array xs -> `List (List.map wire_to_yojson xs)
  | Wire.Assoc kvs ->
      `Assoc (List.map (fun (k, v) -> (k, wire_to_yojson v)) kvs)

let rec wire_of_yojson : Yojson.Safe.t -> (Wire.t, string) result = function
  | `Null -> Ok Wire.Null
  | `Bool b -> Ok (Wire.Bool b)
  | `Int n ->
      let i32 = Int32.of_int n in
      if Int32.to_int i32 = n then Ok (Wire.Int32 i32)
      else Error "Integer out of 32-bit signed range in Wire.t"
  | `Intlit s -> (
      match Int32.of_string_opt s with
      | Some n -> Ok (Wire.Int32 n)
      | None -> Error "Integer literal out of 32-bit signed range in Wire.t")
  | `String s -> Ok (Wire.String s)
  | `Assoc [ ("$bigint", `String s) ] -> (
      match Int64.of_string_opt s with
      | Some n -> Ok (Wire.Int64_bigint n)
      | None -> Error "Invalid $bigint integer string in Wire.t")
  | `List xs ->
      let rec loop acc = function
        | [] -> Ok (Wire.Array (List.rev acc))
        | x :: tl -> (
            match wire_of_yojson x with
            | Ok w -> loop (w :: acc) tl
            | Error _ as e -> e)
      in
      loop [] xs
  | `Assoc kvs ->
      let rec loop acc = function
        | [] -> Ok (Wire.Assoc (List.rev acc))
        | (k, v) :: tl -> (
            match wire_of_yojson v with
            | Ok w -> loop ((k, w) :: acc) tl
            | Error _ as e -> e)
      in
      loop [] kvs
  | `Float _ -> Error "Floating-point values are not supported in Wire.t"

let is_iso_date s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then false
  else
    let digits i n =
      let ok = ref true in
      for k = i to i + n - 1 do
        match s.[k] with '0' .. '9' -> () | _ -> ok := false
      done;
      !ok
    in
    if not (digits 0 4 && digits 5 2 && digits 8 2) then false
    else
      let y = int_of_string (String.sub s 0 4) in
      let m = int_of_string (String.sub s 5 2) in
      let d = int_of_string (String.sub s 8 2) in
      match Ptime.of_date (y, m, d) with Some _ -> true | None -> false

let is_rfc3339_utc s =
  let len = String.length s in
  if len < 20 || s.[len - 1] <> 'Z' then false
  else match Ptime.of_rfc3339 s with Ok (_, Some 0, _) -> true | _ -> false

let rec encode : type a. a Contract.t -> a -> Yojson.Safe.t =
 fun contract value ->
  match contract with
  | Contract.String -> `String value
  | Contract.Bool -> `Bool value
  | Contract.Int32_count ->
      let n = Camavel_shared.Ids.Int32_count.to_int32 value in
      `Int (Int32.to_int n)
  | Contract.Int64_bigint ->
      `Assoc [ ("$bigint", `String (Int64.to_string value)) ]
  | Contract.Iso_date -> `String value
  | Contract.Rfc3339_utc -> `String value
  | Contract.Id { to_string; _ } -> `String (to_string value)
  | Contract.Option inner -> (
      match value with None -> `Null | Some v -> encode inner v)
  | Contract.Patch inner -> (
      match value with
      | Camavel_shared.Patch.Keep -> `Null
      | Camavel_shared.Patch.Clear -> `Null
      | Camavel_shared.Patch.Set v -> encode inner v)
  | Contract.List inner -> `List (List.map (encode inner) value)
  | Contract.Object { fields; _ } -> `Assoc (encode_obj fields value)
  | Contract.Variant { discriminator; cases; _ } ->
      encode_variant discriminator cases value
  | Contract.Custom { to_wire; _ } -> wire_to_yojson (to_wire value)
  | Contract.Named { inner; _ } -> encode inner value

and encode_obj : type obj ctor.
    (obj, ctor) Contract.obj -> obj -> (string * Yojson.Safe.t) list =
 fun fields value ->
  match fields with
  | Contract.Done _ -> []
  | Contract.Field { name; codec; get; rest } ->
      let prev = encode_obj rest value in
      prev @ [ (name, encode codec (get value)) ]
  | Contract.Patch_field { name; codec; get; rest } -> (
      let prev = encode_obj rest value in
      match get value with
      | Camavel_shared.Patch.Keep -> prev
      | Camavel_shared.Patch.Clear -> prev @ [ (name, `Null) ]
      | Camavel_shared.Patch.Set v -> prev @ [ (name, encode codec v) ])

and encode_variant : type a.
    string -> a Contract.variant_case list -> a -> Yojson.Safe.t =
 fun discriminator cases value ->
  let rec loop = function
    | [] ->
        failwith
          "Contract_yojson.encode_variant: non-exhaustive variant projection"
    | Contract.Case { tag; fields; project; _ } :: tl -> (
        match project value with
        | None -> loop tl
        | Some payload ->
            let encoded_fields = encode_obj fields payload in
            `Assoc ((discriminator, `String tag) :: encoded_fields))
  in
  loop cases

let parse_int32_json rev_path = function
  | `Int n ->
      let i32 = Int32.of_int n in
      if Int32.to_int i32 <> n then
        err rev_path "Integer out of 32-bit signed range"
      else
        Camavel_shared.Ids.Int32_count.of_int32 i32
        |> Result.map_error (fun m ->
            [ { path = List.rev rev_path; message = m } ])
  | `Intlit s -> (
      match Int32.of_string_opt s with
      | None -> err rev_path "Integer out of 32-bit signed range"
      | Some n ->
          Camavel_shared.Ids.Int32_count.of_int32 n
          |> Result.map_error (fun m ->
              [ { path = List.rev rev_path; message = m } ]))
  | _ -> err rev_path "Expected 32-bit integer"

let parse_int64_bigint rev_path = function
  | `Assoc [ ("$bigint", `String s) ] | `String s -> (
      match Int64.of_string_opt s with
      | Some n -> Ok n
      | None -> err rev_path "Invalid 64-bit integer string")
  | _ -> err rev_path "Expected {\"$bigint\": \"...\"} or 64-bit integer string"

let rec decode_at : type a.
    string list ->
    a Contract.t ->
    Yojson.Safe.t ->
    (a, decode_error list) result =
 fun rev_path contract json ->
  match contract with
  | Contract.String -> (
      match json with `String s -> Ok s | _ -> err rev_path "Expected string")
  | Contract.Bool -> (
      match json with `Bool b -> Ok b | _ -> err rev_path "Expected boolean")
  | Contract.Int32_count -> parse_int32_json rev_path json
  | Contract.Int64_bigint -> parse_int64_bigint rev_path json
  | Contract.Iso_date -> (
      match json with
      | `String s when is_iso_date s -> Ok s
      | `String _ -> err rev_path "Expected ISO-8601 date YYYY-MM-DD"
      | _ -> err rev_path "Expected ISO-8601 date string")
  | Contract.Rfc3339_utc -> (
      match json with
      | `String s when is_rfc3339_utc s -> Ok s
      | `String _ -> err rev_path "Expected RFC 3339 UTC timestamp ending in Z"
      | _ -> err rev_path "Expected RFC 3339 UTC string")
  | Contract.Id { of_string; _ } -> (
      match json with
      | `String s -> (
          match of_string s with
          | Ok id -> Ok id
          | Error msg -> err rev_path msg)
      | _ -> err rev_path "Expected string identifier")
  | Contract.Option inner -> (
      match json with
      | `Null -> Ok None
      | other -> Result.map Option.some (decode_at rev_path inner other))
  | Contract.Patch inner -> (
      match json with
      | `Null -> Ok Camavel_shared.Patch.Clear
      | other ->
          Result.map
            (fun v -> Camavel_shared.Patch.Set v)
            (decode_at rev_path inner other))
  | Contract.List inner -> (
      match json with
      | `List items ->
          let rec loop idx acc errs = function
            | [] ->
                if errs = [] then Ok (List.rev acc) else Error (List.rev errs)
            | item :: rest -> (
                let seg = string_of_int idx in
                match decode_at (seg :: rev_path) inner item with
                | Ok v -> loop (idx + 1) (v :: acc) errs rest
                | Error item_errs ->
                    loop (idx + 1) acc (List.rev_append item_errs errs) rest)
          in
          loop 0 [] [] items
      | _ -> err rev_path "Expected JSON array")
  | Contract.Object { fields; _ } -> (
      match json with
      | `Assoc kvs -> decode_obj rev_path kvs fields
      | _ -> err rev_path "Expected JSON object")
  | Contract.Variant { discriminator; cases; _ } -> (
      match json with
      | `Assoc kvs -> (
          match List.assoc_opt discriminator kvs with
          | None ->
              err (discriminator :: rev_path) "Missing variant discriminator"
          | Some (`String tag) ->
              decode_variant rev_path discriminator tag kvs cases
          | Some _ ->
              err (discriminator :: rev_path) "Expected string discriminator")
      | _ -> err rev_path "Expected JSON object for tagged variant")
  | Contract.Custom { of_wire; _ } -> (
      match wire_of_yojson json with
      | Error msg -> err rev_path msg
      | Ok w -> (
          match of_wire w with Ok v -> Ok v | Error msg -> err rev_path msg))
  | Contract.Named { inner; _ } -> decode_at rev_path inner json

and decode_obj : type obj ctor.
    string list ->
    (string * Yojson.Safe.t) list ->
    (obj, ctor) Contract.obj ->
    (ctor, decode_error list) result =
 fun rev_path kvs fields ->
  match fields with
  | Contract.Done ctor -> Ok ctor
  | Contract.Field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path kvs rest in
      let field_json =
        match List.assoc_opt name kvs with
        | Some v -> Some v
        | None -> (
            match codec with Contract.Option _ -> Some `Null | _ -> None)
      in
      let field_res =
        match field_json with
        | Some v -> decode_at (name :: rev_path) codec v
        | None -> err (name :: rev_path) "Missing required field"
      in
      match (rest_res, field_res) with
      | Ok fn, Ok v -> Ok (fn v)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e1, Ok _ -> Error e1
      | Ok _, Error e2 -> Error e2)
  | Contract.Patch_field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path kvs rest in
      let patch_res =
        match List.assoc_opt name kvs with
        | None -> Ok Camavel_shared.Patch.Keep
        | Some `Null -> Ok Camavel_shared.Patch.Clear
        | Some v ->
            Result.map
              (fun parsed -> Camavel_shared.Patch.Set parsed)
              (decode_at (name :: rev_path) codec v)
      in
      match (rest_res, patch_res) with
      | Ok fn, Ok p -> Ok (fn p)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e1, Ok _ -> Error e1
      | Ok _, Error e2 -> Error e2)

and decode_variant : type a.
    string list ->
    string ->
    string ->
    (string * Yojson.Safe.t) list ->
    a Contract.variant_case list ->
    (a, decode_error list) result =
 fun rev_path discriminator tag kvs cases ->
  let rec find_case = function
    | [] -> err (discriminator :: rev_path) ("Unknown variant tag: " ^ tag)
    | Contract.Case { tag = c_tag; fields; inject; _ } :: tl ->
        if String.equal c_tag tag then
          Result.map inject (decode_obj rev_path kvs fields)
        else find_case tl
  in
  find_case cases

let decode contract json = decode_at [] contract json

type custom_check =
  | Custom_check : {
      name : string;
      fixture : string;
      to_wire : 'a -> Wire.t;
      of_wire : Wire.t -> ('a, string) result;
      equal : 'a -> 'a -> bool;
    }
      -> custom_check

let collect_customs (contracts : Contract.any list) : custom_check list =
  let seen_custom = Hashtbl.create 16 in
  let seen_named = Hashtbl.create 32 in
  let acc = ref [] in
  let rec visit : type a. a Contract.t -> unit = function
    | Contract.String | Contract.Bool | Contract.Int32_count
    | Contract.Int64_bigint | Contract.Iso_date | Contract.Rfc3339_utc
    | Contract.Id _ ->
        ()
    | Contract.Option inner -> visit inner
    | Contract.Patch inner -> visit inner
    | Contract.List inner -> visit inner
    | Contract.Named { inner; _ } -> visit inner
    | Contract.Object { name; fields } ->
        if not (Hashtbl.mem seen_named ("obj:" ^ name)) then (
          Hashtbl.add seen_named ("obj:" ^ name) ();
          visit_obj fields)
    | Contract.Variant { name; cases; _ } ->
        if not (Hashtbl.mem seen_named ("var:" ^ name)) then (
          Hashtbl.add seen_named ("var:" ^ name) ();
          List.iter
            (fun (Contract.Case { fields; _ }) -> visit_obj fields)
            cases)
    | Contract.Custom { name; fixture; to_wire; of_wire; equal; _ } ->
        let key = (name, fixture) in
        if not (Hashtbl.mem seen_custom key) then (
          Hashtbl.add seen_custom key ();
          acc := Custom_check { name; fixture; to_wire; of_wire; equal } :: !acc)
  and visit_obj : type o c. (o, c) Contract.obj -> unit = function
    | Contract.Done _ -> ()
    | Contract.Field { codec; rest; _ } ->
        visit_obj rest;
        visit codec
    | Contract.Patch_field { codec; rest; _ } ->
        visit_obj rest;
        visit codec
  in
  List.iter (fun (Contract.Any c) -> visit c) contracts;
  List.rev !acc

let is_safe_relative_fixture path =
  let trimmed = String.trim path in
  if String.length trimmed = 0 then false
  else if Filename.is_relative trimmed = false then false
  else
    let parts = String.split_on_char '/' trimmed in
    not (List.exists (fun p -> String.equal p "..") parts)

let verify_one_custom ~fixtures_dir
    (Custom_check { name; fixture; to_wire; of_wire; equal }) =
  let fail reason = Error { contract_name = name; fixture; reason } in
  if not (is_safe_relative_fixture fixture) then
    fail "Fixture path must be a non-empty relative path without '..'"
  else
    let full_path = Filename.concat fixtures_dir fixture in
    if not (Sys.file_exists full_path) then
      fail (Printf.sprintf "Missing fixture file: %s" full_path)
    else
      match Yojson.Safe.from_file full_path with
      | exception Sys_error msg -> fail ("Failed to read fixture: " ^ msg)
      | exception Yojson.Json_error msg ->
          fail ("Invalid JSON in fixture: " ^ msg)
      | `List [] -> fail "Fixture JSON array must contain at least one case"
      | `List items ->
          let rec check_items idx = function
            | [] -> Ok ()
            | item :: rest -> (
                match wire_of_yojson item with
                | Error msg ->
                    fail
                      (Printf.sprintf "Fixture entry %d invalid wire value: %s"
                         idx msg)
                | Ok w1 -> (
                    match of_wire w1 with
                    | Error msg ->
                        fail
                          (Printf.sprintf "Fixture entry %d decode failed: %s"
                             idx msg)
                    | Ok v1 -> (
                        let w2 = to_wire v1 in
                        if not (Wire.equal w1 w2) then
                          fail
                            (Printf.sprintf
                               "Fixture entry %d wire round-trip mismatch" idx)
                        else
                          let re_json =
                            wire_to_yojson w2 |> Yojson.Safe.to_string
                            |> Yojson.Safe.from_string
                          in
                          match wire_of_yojson re_json with
                          | Error msg ->
                              fail
                                (Printf.sprintf
                                   "Fixture entry %d JSON re-parse failed: %s"
                                   idx msg)
                          | Ok w3 -> (
                              match of_wire w3 with
                              | Error msg ->
                                  fail
                                    (Printf.sprintf
                                       "Fixture entry %d second decode failed: \
                                        %s"
                                       idx msg)
                              | Ok v2 ->
                                  if not (equal v1 v2) then
                                    fail
                                      (Printf.sprintf
                                         "Fixture entry %d value equality \
                                          mismatch"
                                         idx)
                                  else check_items (idx + 1) rest))))
          in
          check_items 0 items
      | _ -> fail "Fixture root must be a non-empty JSON array"

let verify_custom_fixtures ~fixtures_dir contracts =
  let customs = collect_customs contracts in
  let errs = ref [] in
  let verified = ref 0 in
  List.iter
    (fun custom ->
      match verify_one_custom ~fixtures_dir custom with
      | Ok () -> incr verified
      | Error e -> errs := e :: !errs)
    customs;
  match List.rev !errs with [] -> Ok !verified | failures -> Error failures
