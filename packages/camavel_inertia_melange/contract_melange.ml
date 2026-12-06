(* MIT License. Direct Js.Json.t interpreter for Camavel_shared.Contract.t. *)

module Wire = Camavel_shared.Contract.Wire
module Contract = Camavel_shared.Contract

type decode_error = { path : string list; message : string }

let format_errors (errs : decode_error list) : string =
  errs
  |> List.map (fun e ->
      let key =
        match e.path with [] -> "<root>" | segs -> String.concat "." segs
      in
      key ^ ": " ^ e.message)
  |> String.concat "; "

let err rev_path message = Error [ { path = List.rev rev_path; message } ]
let is_js_bigint (v : Js.Json.t) : bool = String.equal (Js.typeof v) "bigint"

let is_js_undefined (v : Js.Json.t) : bool =
  String.equal (Js.typeof v) "undefined"

let js_bigint_to_string : Js.Json.t -> string =
  [%mel.raw {| function(v) { return v.toString(); } |}]

let is_js_integer : float -> bool =
  [%mel.raw {| function(n) { return Number.isInteger(n); } |}]

let dict_has_own : Js.Json.t Js.Dict.t -> string -> bool =
  [%mel.raw
    {| function(o, k) { return Object.prototype.hasOwnProperty.call(o, k); } |}]

let dict_own_keys : Js.Json.t Js.Dict.t -> string array =
  [%mel.raw {| function(o) { return Object.keys(o); } |}]

let is_js_null : Js.Json.t -> bool =
  [%mel.raw {| function(v) { return v === null; } |}]

let is_js_array : Js.Json.t -> bool =
  [%mel.raw {| function(v) { return Array.isArray(v); } |}]

let is_plain_js_object (v : Js.Json.t) : bool =
  String.equal (Js.typeof v) "object"
  && (not (is_js_null v))
  && not (is_js_array v)

let is_canonical_int64_string s =
  let len = String.length s in
  if len = 0 then false
  else if String.equal s "0" then true
  else
    let start = if s.[0] = '-' then if len >= 2 then 1 else -1 else 0 in
    if start < 0 then false
    else
      let first = s.[start] in
      if first < '1' || first > '9' then false
      else
        let ok = ref true in
        for i = start + 1 to len - 1 do
          let ch = String.unsafe_get s i in
          if ch < '0' || ch > '9' then ok := false
        done;
        !ok

let parse_int64_decimal_string s =
  if not (is_canonical_int64_string s) then None
  else
    match Int64.of_string_opt s with
    | Some n when String.equal (Int64.to_string n) s -> Some n
    | _ -> None

let min_int32_float = -2147483648.0
let max_int32_float = 2147483647.0

let float_to_int32_opt (f : float) : int32 option =
  if is_js_integer f && f >= min_int32_float && f <= max_int32_float then
    Some (Int32.of_float f)
  else None

let make_bigint_json (n : int64) : Js.Json.t =
  let d = Js.Dict.empty () in
  Js.Dict.set d "$bigint" (Js.Json.string (Int64.to_string n));
  Js.Json.object_ d

let rec wire_to_json : Wire.t -> Js.Json.t = function
  | Wire.Null -> Js.Json.null
  | Wire.Bool b -> Js.Json.boolean b
  | Wire.Int32 n -> Js.Json.number (Int32.to_float n)
  | Wire.Int64_bigint n -> make_bigint_json n
  | Wire.String s -> Js.Json.string s
  | Wire.Array xs -> Js.Json.array (Array.of_list (List.map wire_to_json xs))
  | Wire.Assoc kvs ->
      let d = Js.Dict.empty () in
      List.iter (fun (k, v) -> Js.Dict.set d k (wire_to_json v)) kvs;
      Js.Json.object_ d

let rec wire_of_json (json : Js.Json.t) : (Wire.t, string) result =
  if is_js_bigint json then
    match parse_int64_decimal_string (js_bigint_to_string json) with
    | Some n -> Ok (Wire.Int64_bigint n)
    | None -> Error "BigInt value out of signed 64-bit range in Wire.t"
  else if is_js_undefined json then Error "Undefined is not supported in Wire.t"
  else
    match Js.Json.classify json with
    | Js.Json.JSONNull -> Ok Wire.Null
    | Js.Json.JSONTrue -> Ok (Wire.Bool true)
    | Js.Json.JSONFalse -> Ok (Wire.Bool false)
    | Js.Json.JSONString s -> Ok (Wire.String s)
    | Js.Json.JSONNumber n -> (
        match float_to_int32_opt n with
        | Some i32 -> Ok (Wire.Int32 i32)
        | None ->
            if is_js_integer n then
              Error "Integer out of 32-bit signed range in Wire.t"
            else Error "Floating-point values are not supported in Wire.t")
    | Js.Json.JSONArray arr ->
        let len = Array.length arr in
        let rec loop idx acc =
          if idx >= len then Ok (Wire.Array (List.rev acc))
          else
            match wire_of_json arr.(idx) with
            | Ok w -> loop (idx + 1) (w :: acc)
            | Error _ as e -> e
        in
        loop 0 []
    | Js.Json.JSONObject dict ->
        let keys = dict_own_keys dict in
        if Array.length keys = 1 && String.equal keys.(0) "$bigint" then
          match Js.Dict.get dict "$bigint" with
          | Some v -> (
              match Js.Json.decodeString v with
              | Some s -> (
                  match parse_int64_decimal_string s with
                  | Some n -> Ok (Wire.Int64_bigint n)
                  | None -> Error "Invalid $bigint integer string in Wire.t")
              | None -> Error "Invalid $bigint integer string in Wire.t")
          | None -> Error "Invalid $bigint integer string in Wire.t"
        else
          let len = Array.length keys in
          let rec loop idx acc =
            if idx >= len then Ok (Wire.Assoc (List.rev acc))
            else
              let k = keys.(idx) in
              match Js.Dict.get dict k with
              | None -> loop (idx + 1) acc
              | Some v -> (
                  match wire_of_json v with
                  | Ok w -> loop (idx + 1) ((k, w) :: acc)
                  | Error _ as e -> e)
          in
          loop 0 []

let is_leap_year y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month y m =
  match m with
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap_year y then 29 else 28
  | _ -> 0

let all_digits s start len =
  if start + len > String.length s then false
  else
    let ok = ref true in
    for i = start to start + len - 1 do
      let ch = String.unsafe_get s i in
      if ch < '0' || ch > '9' then ok := false
    done;
    !ok

let is_iso_date s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then false
  else if not (all_digits s 0 4 && all_digits s 5 2 && all_digits s 8 2) then
    false
  else
    let y = int_of_string (String.sub s 0 4) in
    let m = int_of_string (String.sub s 5 2) in
    let d = int_of_string (String.sub s 8 2) in
    m >= 1 && m <= 12 && d >= 1 && d <= days_in_month y m

let is_rfc3339_utc s =
  let len = String.length s in
  if len < 20 || s.[len - 1] <> 'Z' then false
  else if not (is_iso_date (String.sub s 0 10)) then false
  else if (s.[10] <> 'T' && s.[10] <> 't') || s.[13] <> ':' || s.[16] <> ':'
  then false
  else if not (all_digits s 11 2 && all_digits s 14 2 && all_digits s 17 2) then
    false
  else
    let hh = int_of_string (String.sub s 11 2) in
    let mm = int_of_string (String.sub s 14 2) in
    let ss = int_of_string (String.sub s 17 2) in
    if hh > 23 || mm > 59 || ss > 60 then false
    else if len = 20 then true
    else s.[19] = '.' && len >= 22 && all_digits s 20 (len - 21)

let rec encode : type a. a Contract.t -> a -> Js.Json.t =
 fun contract value ->
  match contract with
  | Contract.String -> Js.Json.string value
  | Contract.Bool -> Js.Json.boolean value
  | Contract.Int32_count ->
      let n = Camavel_shared.Ids.Int32_count.to_int32 value in
      Js.Json.number (Int32.to_float n)
  | Contract.Int64_bigint -> make_bigint_json value
  | Contract.Iso_date -> Js.Json.string value
  | Contract.Rfc3339_utc -> Js.Json.string value
  | Contract.Id { to_string; _ } -> Js.Json.string (to_string value)
  | Contract.Option inner -> (
      match value with None -> Js.Json.null | Some v -> encode inner v)
  | Contract.Patch inner -> (
      match value with
      | Camavel_shared.Patch.Keep -> Js.Json.null
      | Camavel_shared.Patch.Clear -> Js.Json.null
      | Camavel_shared.Patch.Set v -> encode inner v)
  | Contract.List inner ->
      Js.Json.array (Array.of_list (List.map (encode inner) value))
  | Contract.Object { fields; _ } ->
      let d = Js.Dict.empty () in
      encode_obj_into d fields value;
      Js.Json.object_ d
  | Contract.Variant { discriminator; cases; _ } ->
      encode_variant discriminator cases value
  | Contract.Custom { to_wire; _ } -> wire_to_json (to_wire value)
  | Contract.Named { inner; _ } -> encode inner value

and encode_obj_into : type obj ctor.
    Js.Json.t Js.Dict.t -> (obj, ctor) Contract.obj -> obj -> unit =
 fun dict fields value ->
  match fields with
  | Contract.Done _ -> ()
  | Contract.Field { name; codec; get; rest } ->
      encode_obj_into dict rest value;
      Js.Dict.set dict name (encode codec (get value))
  | Contract.Patch_field { name; codec; get; rest } -> (
      encode_obj_into dict rest value;
      match get value with
      | Camavel_shared.Patch.Keep -> ()
      | Camavel_shared.Patch.Clear -> Js.Dict.set dict name Js.Json.null
      | Camavel_shared.Patch.Set v -> Js.Dict.set dict name (encode codec v))

and encode_variant : type a.
    string -> a Contract.variant_case list -> a -> Js.Json.t =
 fun discriminator cases value ->
  let rec loop = function
    | [] ->
        failwith
          "Contract_melange.encode_variant: non-exhaustive variant projection"
    | Contract.Case { tag; fields; project; _ } :: tl -> (
        match project value with
        | None -> loop tl
        | Some payload ->
            let d = Js.Dict.empty () in
            Js.Dict.set d discriminator (Js.Json.string tag);
            encode_obj_into d fields payload;
            Js.Json.object_ d)
  in
  loop cases

let rec is_option_codec : type a. a Contract.t -> bool = function
  | Contract.Option _ -> true
  | Contract.Named { inner; _ } -> is_option_codec inner
  | _ -> false

let parse_int32_json rev_path (json : Js.Json.t) =
  if is_js_bigint json || is_js_undefined json then
    err rev_path "Expected 32-bit integer"
  else
    match Js.Json.classify json with
    | Js.Json.JSONNumber n -> (
        match float_to_int32_opt n with
        | Some i32 ->
            Camavel_shared.Ids.Int32_count.of_int32 i32
            |> Result.map_error (fun m ->
                [ { path = List.rev rev_path; message = m } ])
        | None -> err rev_path "Integer out of 32-bit signed range")
    | _ -> err rev_path "Expected 32-bit integer"

let parse_int64_bigint rev_path (json : Js.Json.t) =
  if is_js_bigint json then
    match parse_int64_decimal_string (js_bigint_to_string json) with
    | Some n -> Ok n
    | None -> err rev_path "64-bit integer out of signed range"
  else if is_js_undefined json then
    err rev_path
      "Expected BigInt, {\"$bigint\": \"...\"}, or 64-bit integer string"
  else
    match Js.Json.classify json with
    | Js.Json.JSONNumber _ ->
        err rev_path
          "Bare JSON number rejected for Int64_bigint (precision loss risk)"
    | Js.Json.JSONString s -> (
        match parse_int64_decimal_string s with
        | Some n -> Ok n
        | None -> err rev_path "Invalid 64-bit integer string")
    | Js.Json.JSONObject dict ->
        let keys = dict_own_keys dict in
        if Array.length keys = 1 && String.equal keys.(0) "$bigint" then
          match Js.Dict.get dict "$bigint" with
          | Some v -> (
              match Js.Json.decodeString v with
              | Some s -> (
                  match parse_int64_decimal_string s with
                  | Some n -> Ok n
                  | None -> err rev_path "Invalid 64-bit integer string")
              | None -> err rev_path "Invalid $bigint wrapper value")
          | None -> err rev_path "Invalid $bigint wrapper value"
        else
          err rev_path
            "Expected BigInt, {\"$bigint\": \"...\"}, or 64-bit integer string"
    | _ ->
        err rev_path
          "Expected BigInt, {\"$bigint\": \"...\"}, or 64-bit integer string"

let rec decode_at : type a.
    string list -> a Contract.t -> Js.Json.t -> (a, decode_error list) result =
 fun rev_path contract json ->
  match contract with
  | Contract.String -> (
      if is_js_bigint json || is_js_undefined json then
        err rev_path "Expected string"
      else
        match Js.Json.classify json with
        | Js.Json.JSONString s -> Ok s
        | _ -> err rev_path "Expected string")
  | Contract.Bool -> (
      if is_js_bigint json || is_js_undefined json then
        err rev_path "Expected boolean"
      else
        match Js.Json.classify json with
        | Js.Json.JSONTrue -> Ok true
        | Js.Json.JSONFalse -> Ok false
        | _ -> err rev_path "Expected boolean")
  | Contract.Int32_count -> parse_int32_json rev_path json
  | Contract.Int64_bigint -> parse_int64_bigint rev_path json
  | Contract.Iso_date -> (
      if is_js_bigint json || is_js_undefined json then
        err rev_path "Expected ISO-8601 date string"
      else
        match Js.Json.classify json with
        | Js.Json.JSONString s when is_iso_date s -> Ok s
        | Js.Json.JSONString _ ->
            err rev_path "Expected ISO-8601 date YYYY-MM-DD"
        | _ -> err rev_path "Expected ISO-8601 date string")
  | Contract.Rfc3339_utc -> (
      if is_js_bigint json || is_js_undefined json then
        err rev_path "Expected RFC 3339 UTC string"
      else
        match Js.Json.classify json with
        | Js.Json.JSONString s when is_rfc3339_utc s -> Ok s
        | Js.Json.JSONString _ ->
            err rev_path "Expected RFC 3339 UTC timestamp ending in Z"
        | _ -> err rev_path "Expected RFC 3339 UTC string")
  | Contract.Id { of_string; _ } -> (
      if is_js_bigint json || is_js_undefined json then
        err rev_path "Expected string identifier"
      else
        match Js.Json.classify json with
        | Js.Json.JSONString s -> (
            match of_string s with
            | Ok id -> Ok id
            | Error msg -> err rev_path msg)
        | _ -> err rev_path "Expected string identifier")
  | Contract.Option inner ->
      if is_js_undefined json || is_js_null json then Ok None
      else Result.map Option.some (decode_at rev_path inner json)
  | Contract.Patch inner ->
      if is_js_undefined json then Ok Camavel_shared.Patch.Keep
      else if is_js_null json then Ok Camavel_shared.Patch.Clear
      else
        Result.map
          (fun v -> Camavel_shared.Patch.Set v)
          (decode_at rev_path inner json)
  | Contract.List inner -> (
      if not (is_js_array json) then err rev_path "Expected JSON array"
      else
        match Js.Json.classify json with
        | Js.Json.JSONArray items ->
            let len = Array.length items in
            let rec loop idx acc errs =
              if idx >= len then
                match errs with
                | [] -> Ok (List.rev acc)
                | _ -> Error (List.rev errs)
              else
                let seg = string_of_int idx in
                match decode_at (seg :: rev_path) inner items.(idx) with
                | Ok v -> loop (idx + 1) (v :: acc) errs
                | Error item_errs ->
                    loop (idx + 1) acc (List.rev_append item_errs errs)
            in
            loop 0 [] []
        | _ -> err rev_path "Expected JSON array")
  | Contract.Object { fields; _ } -> (
      if not (is_plain_js_object json) then err rev_path "Expected JSON object"
      else
        match Js.Json.classify json with
        | Js.Json.JSONObject dict -> decode_obj rev_path dict fields
        | _ -> err rev_path "Expected JSON object")
  | Contract.Variant { discriminator; cases; _ } -> (
      if not (is_plain_js_object json) then
        err rev_path "Expected JSON object for tagged variant"
      else
        match Js.Json.classify json with
        | Js.Json.JSONObject dict -> (
            if not (dict_has_own dict discriminator) then
              err (discriminator :: rev_path) "Missing variant discriminator"
            else
              match Js.Dict.get dict discriminator with
              | None ->
                  err
                    (discriminator :: rev_path)
                    "Missing variant discriminator"
              | Some tag_json -> (
                  if is_js_bigint tag_json || is_js_undefined tag_json then
                    err
                      (discriminator :: rev_path)
                      "Expected string discriminator"
                  else
                    match Js.Json.classify tag_json with
                    | Js.Json.JSONString tag ->
                        decode_variant rev_path discriminator tag dict cases
                    | _ ->
                        err
                          (discriminator :: rev_path)
                          "Expected string discriminator"))
        | _ -> err rev_path "Expected JSON object for tagged variant")
  | Contract.Custom { of_wire; _ } -> (
      match wire_of_json json with
      | Error msg -> err rev_path msg
      | Ok w -> (
          match of_wire w with Ok v -> Ok v | Error msg -> err rev_path msg))
  | Contract.Named { inner; _ } -> decode_at rev_path inner json

and decode_obj : type obj ctor.
    string list ->
    Js.Json.t Js.Dict.t ->
    (obj, ctor) Contract.obj ->
    (ctor, decode_error list) result =
 fun rev_path dict fields ->
  match fields with
  | Contract.Done ctor -> Ok ctor
  | Contract.Field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path dict rest in
      let own_val =
        if dict_has_own dict name then
          match Js.Dict.get dict name with
          | Some v when not (is_js_undefined v) -> Some v
          | _ -> None
        else None
      in
      let field_res =
        match own_val with
        | Some v -> decode_at (name :: rev_path) codec v
        | None ->
            if is_option_codec codec then
              decode_at (name :: rev_path) codec Js.Json.null
            else err (name :: rev_path) "Missing required field"
      in
      match (rest_res, field_res) with
      | Ok fn, Ok v -> Ok (fn v)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e1, Ok _ -> Error e1
      | Ok _, Error e2 -> Error e2)
  | Contract.Patch_field { name; codec; rest; _ } -> (
      let rest_res = decode_obj rev_path dict rest in
      let patch_res =
        if not (dict_has_own dict name) then Ok Camavel_shared.Patch.Keep
        else
          match Js.Dict.get dict name with
          | None -> Ok Camavel_shared.Patch.Keep
          | Some v when is_js_undefined v -> Ok Camavel_shared.Patch.Keep
          | Some v when is_js_null v -> Ok Camavel_shared.Patch.Clear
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
    Js.Json.t Js.Dict.t ->
    a Contract.variant_case list ->
    (a, decode_error list) result =
 fun rev_path discriminator tag dict cases ->
  let rec find_case = function
    | [] -> err (discriminator :: rev_path) ("Unknown variant tag: " ^ tag)
    | Contract.Case { tag = c_tag; fields; inject; _ } :: tl ->
        if String.equal c_tag tag then
          Result.map inject (decode_obj rev_path dict fields)
        else find_case tl
  in
  find_case cases

let decode_detailed contract json = decode_at [] contract json

let decode contract json =
  match decode_detailed contract json with
  | Ok v -> Ok v
  | Error errs -> Error (format_errors errs)
