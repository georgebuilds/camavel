type w3c_traceparent = { trace_id : string; parent_id : string; sampled : bool }

type request_id_error =
  [ `Empty | `Too_long of int | `Invalid_char of char | `All_zero ]

type t = {
  correlation_id : string;
  trace_id : string;
  span_id : string;
  parent_span_id : string option;
  sampled : bool;
}

let key : t Eio.Fiber.key = Eio.Fiber.create_key ()
let current () = try Eio.Fiber.get key with Stdlib.Effect.Unhandled _ -> None

let current_correlation_id () =
  match current () with Some ctx -> Some ctx.correlation_id | None -> None

let with_context ctx fn = Eio.Fiber.with_binding key ctx fn
let is_ows = function ' ' | '\t' -> true | _ -> false

let trim_ows s =
  let len = String.length s in
  let i = ref 0 in
  while !i < len && is_ows s.[!i] do
    incr i
  done;
  let j = ref len in
  while !j > !i && is_ows s.[!j - 1] do
    decr j
  done;
  if !i = 0 && !j = len then s else String.sub s !i (!j - !i)

let is_request_id_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '-' -> true
  | _ -> false

let validate_request_id raw =
  let s = trim_ows raw in
  let len = String.length s in
  if len = 0 then Error `Empty
  else if len > 128 then Error (`Too_long len)
  else
    let rec check i all_zero_or_dash =
      if i >= len then if all_zero_or_dash then Error `All_zero else Ok s
      else
        let c = s.[i] in
        if not (is_request_id_char c) then Error (`Invalid_char c)
        else
          let next_zero = all_zero_or_dash && (c = '0' || c = '-') in
          check (i + 1) next_zero
    in
    check 0 true

let is_lower_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

let is_any_hex = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let is_all_zero s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true else if s.[i] <> '0' then false else loop (i + 1)
  in
  loop 0

let is_valid_lower_hex_nonzero ~expected_len s =
  if String.length s <> expected_len then false
  else
    let rec loop i all_zero =
      if i >= expected_len then not all_zero
      else
        let c = s.[i] in
        if not (is_lower_hex c) then false
        else loop (i + 1) (all_zero && c = '0')
    in
    loop 0 true

let trace_id_of_request_id_opt s =
  let len = String.length s in
  if len = 32 then
    let rec all_hex i =
      if i >= 32 then true
      else if is_any_hex s.[i] then all_hex (i + 1)
      else false
    in
    if all_hex 0 then
      let lower = String.lowercase_ascii s in
      if is_all_zero lower then None else Some lower
    else None
  else if
    len = 36 && s.[8] = '-' && s.[13] = '-' && s.[18] = '-' && s.[23] = '-'
  then (
    let buf = Bytes.create 32 in
    let pos = ref 0 in
    let ok = ref true in
    for i = 0 to 35 do
      if i = 8 || i = 13 || i = 18 || i = 23 then ()
      else
        let c = s.[i] in
        if is_any_hex c then (
          Bytes.set buf !pos (Char.lowercase_ascii c);
          incr pos)
        else ok := false
    done;
    if !ok then
      let candidate = Bytes.to_string buf in
      if is_all_zero candidate then None else Some candidate
    else None)
  else None

let hex_digit_val = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | _ -> None

let parse_traceparent raw =
  let s = trim_ows raw in
  if String.length s <> 55 then None
  else if s.[2] <> '-' || s.[35] <> '-' || s.[52] <> '-' then None
  else
    let version = String.sub s 0 2 in
    if not (String.equal version "00") then None
    else
      let trace_id = String.sub s 3 32 in
      let parent_id = String.sub s 36 16 in
      let flags_hi = hex_digit_val s.[53] in
      let flags_lo = hex_digit_val s.[54] in
      if
        is_valid_lower_hex_nonzero ~expected_len:32 trace_id
        && is_valid_lower_hex_nonzero ~expected_len:16 parent_id
      then
        match (flags_hi, flags_lo) with
        | Some hi, Some lo ->
            let flags = (hi lsl 4) lor lo in
            Some { trace_id; parent_id; sampled = flags land 0x01 <> 0 }
        | _ -> None
      else None

let format_traceparent ctx =
  Printf.sprintf "00-%s-%s-%s" ctx.trace_id ctx.span_id
    (if ctx.sampled then "01" else "00")

let meta_field_name = "_camavel_meta"
let envelope_field_name = "_camavel_envelope"

let meta_to_yojson (ctx : t) : Yojson.Safe.t =
  `Assoc
    [
      ("correlationId", `String ctx.correlation_id);
      ("traceId", `String ctx.trace_id);
      ("parentSpanId", `String ctx.span_id);
      ("sampled", `Bool ctx.sampled);
    ]

let meta_of_yojson (json : Yojson.Safe.t) : t option =
  match json with
  | `Assoc kvs -> (
      let corr_opt =
        match List.assoc_opt "correlationId" kvs with
        | Some (`String raw) -> (
            match validate_request_id raw with
            | Ok v -> Some v
            | Error _ -> None)
        | _ -> None
      in
      let trace_opt =
        match List.assoc_opt "traceId" kvs with
        | Some (`String tid)
          when is_valid_lower_hex_nonzero ~expected_len:32 tid ->
            Some tid
        | _ -> None
      in
      let parent_span_opt =
        let raw_span =
          match List.assoc_opt "parentSpanId" kvs with
          | Some (`String s) -> Some s
          | _ -> (
              match List.assoc_opt "spanId" kvs with
              | Some (`String s) -> Some s
              | _ -> None)
        in
        match raw_span with
        | Some sid when is_valid_lower_hex_nonzero ~expected_len:16 sid ->
            Some sid
        | _ -> None
      in
      let sampled =
        match List.assoc_opt "sampled" kvs with
        | Some (`Bool b) -> b
        | _ -> true
      in
      match (corr_opt, trace_opt) with
      | Some correlation_id, Some trace_id ->
          let span_id =
            Option.value parent_span_opt ~default:"0000000000000001"
          in
          Some
            {
              correlation_id;
              trace_id;
              span_id;
              parent_span_id = parent_span_opt;
              sampled;
            }
      | _ -> None)
  | _ -> None

let embed_in_job_payload ctx_opt payload =
  match ctx_opt with
  | None -> payload
  | Some ctx -> (
      let meta_json = meta_to_yojson ctx in
      match payload with
      | `Assoc kvs
        when (not (List.mem_assoc meta_field_name kvs))
             && not (List.mem_assoc envelope_field_name kvs) ->
          `Assoc ((meta_field_name, meta_json) :: kvs)
      | _ ->
          `Assoc
            [
              (envelope_field_name, `Int 1);
              (meta_field_name, meta_json);
              ("data", payload);
            ])

let unwrap_job_payload json =
  match json with
  | `Assoc kvs -> (
      match
        (List.assoc_opt envelope_field_name kvs, List.assoc_opt "data" kvs)
      with
      | Some (`Int 1), Some inner ->
          let meta_opt =
            Option.bind (List.assoc_opt meta_field_name kvs) meta_of_yojson
          in
          (meta_opt, inner)
      | _ ->
          if List.mem_assoc meta_field_name kvs then
            let meta_opt =
              Option.bind (List.assoc_opt meta_field_name kvs) meta_of_yojson
            in
            let clean =
              List.filter
                (fun (k, _) -> not (String.equal k meta_field_name))
                kvs
            in
            (meta_opt, `Assoc clean)
          else (None, json))
  | _ -> (None, json)

let extract_from_payload_string raw =
  match Yojson.Safe.from_string raw with
  | json -> fst (unwrap_job_payload json)
  | exception Yojson.Json_error _ -> None
