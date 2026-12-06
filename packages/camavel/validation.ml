module Field_errors = Camavel_http.Field_errors

type 'a t = ('a, Field_errors.t) result

let ok x = Ok x
let error field msg = Error (Field_errors.singleton field msg)
let of_field_errors errs = Error errs

let of_result ~field = function
  | Ok v -> Ok v
  | Error msg -> Error (Field_errors.singleton field msg)

let map f = function Ok x -> Ok (f x) | Error _ as e -> e

let both a b =
  match (a, b) with
  | Ok x, Ok y -> Ok (x, y)
  | Error e1, Error e2 -> Error (Field_errors.merge e1 e2)
  | Error e, Ok _ | Ok _, Error e -> Error e

let and_then v fn = match v with Ok x -> fn x | Error _ as e -> e

let humanize_field field =
  let len = String.length field in
  if len = 0 then "Field"
  else
    let buf = Buffer.create len in
    for i = 0 to len - 1 do
      let c = field.[i] in
      if c = '_' || c = '.' then Buffer.add_char buf ' '
      else if i = 0 then Buffer.add_char buf (Char.uppercase_ascii c)
      else Buffer.add_char buf c
    done;
    Buffer.contents buf

let utf8_char_count s =
  let len = String.length s in
  let rec loop i count =
    if i >= len then Ok count
    else
      let dec = String.get_utf_8_uchar s i in
      if not (Uchar.utf_decode_is_valid dec) then Error `Invalid_utf8
      else loop (i + Uchar.utf_decode_length dec) (count + 1)
  in
  loop 0 0

let is_unicode_whitespace u =
  let cp = Uchar.to_int u in
  match cp with
  | 0x09 | 0x0A | 0x0B | 0x0C | 0x0D | 0x20 | 0x85 | 0xA0 | 0x1680 | 0x2028
  | 0x2029 | 0x202F | 0x205F | 0x3000 | 0xFEFF ->
      true
  | c when c >= 0x2000 && c <= 0x200A -> true
  | _ -> false

let trim_utf8 s =
  let len = String.length s in
  let rec scan i first last_end =
    if i >= len then
      match first with
      | None -> Ok ""
      | Some start -> Ok (String.sub s start (last_end - start))
    else
      let dec = String.get_utf_8_uchar s i in
      if not (Uchar.utf_decode_is_valid dec) then Error `Invalid_utf8
      else
        let next_i = i + Uchar.utf_decode_length dec in
        let u = Uchar.utf_decode_uchar dec in
        if is_unicode_whitespace u then scan next_i first last_end
        else
          let first' = match first with None -> Some i | Some _ -> first in
          scan next_i first' next_i
  in
  scan 0 None 0

let required ~field ?message = function
  | Some v -> Ok v
  | None ->
      let msg =
        Option.value message
          ~default:(Printf.sprintf "%s is required." (humanize_field field))
      in
      error field msg

let trimmed_non_empty ~field ?message raw_opt =
  let default_msg =
    Option.value message
      ~default:(Printf.sprintf "%s is required." (humanize_field field))
  in
  match raw_opt with
  | None -> error field default_msg
  | Some s -> (
      match trim_utf8 s with
      | Error `Invalid_utf8 ->
          error field
            (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
      | Ok "" -> error field default_msg
      | Ok trimmed -> Ok trimmed)

let required_string ~field ?(trim = true) raw_opt =
  match raw_opt with
  | None -> error field (Printf.sprintf "%s is required" field)
  | Some s ->
      let value = if trim then String.trim s else s in
      if value = "" then error field (Printf.sprintf "%s cannot be empty" field)
      else Ok value

let optional_string ?(trim = true) raw_opt =
  match raw_opt with
  | None -> Ok None
  | Some s ->
      let value = if trim then String.trim s else s in
      if value = "" then Ok None else Ok (Some value)

let min_chars ~field ~min ?message s =
  match utf8_char_count s with
  | Error `Invalid_utf8 ->
      error field
        (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
  | Ok n when n < min ->
      let msg =
        Option.value message
          ~default:
            (Printf.sprintf "%s must be at least %d characters."
               (humanize_field field) min)
      in
      error field msg
  | Ok _ -> Ok s

let max_chars ~field ~max ?message s =
  match utf8_char_count s with
  | Error `Invalid_utf8 ->
      error field
        (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
  | Ok n when n > max ->
      let msg =
        Option.value message
          ~default:
            (Printf.sprintf "%s must be at most %d characters."
               (humanize_field field) max)
      in
      error field msg
  | Ok _ -> Ok s

let byte_bounds ~field ~min_bytes ~max_bytes ?message s =
  let len = String.length s in
  if len < min_bytes || len > max_bytes then
    let msg =
      Option.value message
        ~default:
          (Printf.sprintf "%s must be between %d and %d bytes."
             (humanize_field field) min_bytes max_bytes)
    in
    error field msg
  else Ok s

let is_domain_label_char = function
  | 'a' .. 'z' | '0' .. '9' | '-' -> true
  | _ -> false

let valid_email_local local =
  let len = String.length local in
  if len < 1 || len > 64 then false
  else if local.[0] = '.' || local.[len - 1] = '.' then false
  else
    let ok = ref true in
    let prev_dot = ref false in
    for i = 0 to len - 1 do
      let c = local.[i] in
      let code = Char.code c in
      if code <= 0x20 || code >= 0x7f then ok := false
      else if c = '.' then (
        if !prev_dot then ok := false;
        prev_dot := true)
      else prev_dot := false
    done;
    !ok

let valid_email_domain domain =
  let len = String.length domain in
  if len < 3 || not (String.contains domain '.') then false
  else
    let labels = String.split_on_char '.' domain in
    List.length labels >= 2
    && List.for_all
         (fun lbl ->
           let l = String.length lbl in
           if l < 1 || l > 63 || lbl.[0] = '-' || lbl.[l - 1] = '-' then false
           else
             let ok = ref true in
             for i = 0 to l - 1 do
               if not (is_domain_label_char lbl.[i]) then ok := false
             done;
             !ok)
         labels

let email ~field ?message raw =
  let invalid () =
    let msg = Option.value message ~default:"Enter a valid email address." in
    error field msg
  in
  match trim_utf8 raw with
  | Error `Invalid_utf8 ->
      error field
        (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
  | Ok trimmed -> (
      let lowered = String.lowercase_ascii trimmed in
      let len = String.length lowered in
      if len < 3 || len > 254 then invalid ()
      else
        match String.split_on_char '@' lowered with
        | [ local; domain ]
          when valid_email_local local && valid_email_domain domain ->
            Ok lowered
        | _ -> invalid ())

let is_slug_alnum = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false

let valid_slug_format ~max_len s =
  let len = String.length s in
  if len < 1 || len > max_len then false
  else if s.[0] = '-' || s.[len - 1] = '-' then false
  else
    let ok = ref true in
    let prev_hyphen = ref false in
    for i = 0 to len - 1 do
      let c = s.[i] in
      if c = '-' then (
        if !prev_hyphen then ok := false;
        prev_hyphen := true)
      else if is_slug_alnum c then prev_hyphen := false
      else ok := false
    done;
    !ok

let slug ~field ?(max_len = 80) ?message raw =
  match trim_utf8 raw with
  | Error `Invalid_utf8 ->
      error field
        (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
  | Ok trimmed ->
      if valid_slug_format ~max_len trimmed then Ok trimmed
      else
        let msg =
          Option.value message
            ~default:
              (Printf.sprintf
                 "%s must use lowercase letters, digits, and single hyphens \
                  (1..%d characters)."
                 (humanize_field field) max_len)
        in
        error field msg

let int_range ~field ~min ~max raw =
  let trimmed = String.trim raw in
  match int_of_string_opt trimmed with
  | Some n when n >= min && n <= max -> Ok n
  | _ ->
      error field
        (Printf.sprintf "%s must be an integer between %d and %d (got %S)" field
           min max trimmed)

let int32_positive ~field raw =
  let trimmed = String.trim raw in
  match Int32.of_string_opt trimmed with
  | Some v when v >= 1l -> (
      match Camavel_shared.Id.Int32_count.of_int32 v with
      | Ok count -> Ok count
      | Error msg -> error field msg)
  | _ ->
      error field
        (Printf.sprintf "%s must be a positive integer." (humanize_field field))

let float_positive ~field raw =
  let trimmed = String.trim raw in
  match float_of_string_opt trimmed with
  | Some f when Float.is_finite f && f > 0.0 -> Ok f
  | _ ->
      error field
        (Printf.sprintf "%s must be a finite positive number (got %S)" field
           trimmed)

let bool_string ~field raw =
  match String.lowercase_ascii (String.trim raw) with
  | "true" | "1" | "yes" | "on" -> Ok true
  | "false" | "0" | "no" | "off" -> Ok false
  | _ ->
      error field
        (Printf.sprintf "%s must be a boolean (true/false/1/0, got %S)" field
           (String.trim raw))

let one_of ~field ?message choices raw =
  let norm = String.lowercase_ascii (String.trim raw) in
  match
    List.find_opt
      (fun (k, _) -> String.equal (String.lowercase_ascii k) norm)
      choices
  with
  | Some (_, v) -> Ok v
  | None ->
      let msg =
        match message with
        | Some m -> m
        | None ->
            let names = String.concat ", " (List.map fst choices) in
            Printf.sprintf "%s must be one of [%s] (got %S)" field names
              (String.trim raw)
      in
      error field msg

let confirmed ~field ~confirmation_field ?message value confirmation_opt =
  let default_msg =
    Option.value message
      ~default:
        (Printf.sprintf "%s confirmation does not match." (humanize_field field))
  in
  match confirmation_opt with
  | Some conf
    when String.length value = String.length conf && Eqaf.equal value conf ->
      Ok value
  | _ -> error confirmation_field default_msg

let optional fn = function
  | None -> Ok None
  | Some raw -> map Option.some (fn raw)

let optional_trimmed ~field fn = function
  | None -> Ok None
  | Some raw -> (
      match trim_utf8 raw with
      | Error `Invalid_utf8 ->
          error field
            (Printf.sprintf "%s must be valid UTF-8." (humanize_field field))
      | Ok "" -> Ok None
      | Ok trimmed -> map Option.some (fn ~field trimmed))

let patch_field ~field ~parse p =
  Camavel_shared.Patch.validate (fun raw -> of_result ~field (parse raw)) p

let patch_required_field ~field ?clear_message ~parse p =
  let msg =
    Option.value clear_message
      ~default:
        (Printf.sprintf "%s is required and cannot be cleared."
           (humanize_field field))
  in
  Camavel_shared.Patch.validate_required
    ~on_clear:(Field_errors.singleton field msg)
    (fun raw -> of_result ~field (parse raw))
    p

let nested ~prefix = function
  | Ok v -> Ok v
  | Error errs -> Error (Field_errors.prefix prefix errs)

let all items =
  let rec loop acc_ok acc_err = function
    | [] ->
        if Field_errors.is_empty acc_err then Ok (List.rev acc_ok)
        else Error acc_err
    | Ok x :: rest -> loop (x :: acc_ok) acc_err rest
    | Error e :: rest -> loop acc_ok (Field_errors.merge acc_err e) rest
  in
  loop [] Field_errors.empty items

let all_indexed ~prefix fn items =
  items
  |> List.mapi (fun idx raw ->
      nested ~prefix:(Printf.sprintf "%s.%d" prefix idx) (fn raw))
  |> all

type unique_rule = {
  constraint_ : string;
  sqlite_columns : string list;
  field : string;
  message : string;
}

let on_unique_field ?sqlite_columns ~constraint_ ~field ~message f =
  Camavel_db.Tx.on_unique ?sqlite_columns ~constraint_
    (fun () -> Field_errors.singleton field message)
    f

let savepoint_on_unique_field tx ?sqlite_columns ~constraint_ ~field ~message f
    =
  Camavel_db.Tx.savepoint_on_unique tx ?sqlite_columns ~constraint_
    (fun () -> Field_errors.singleton field message)
    f

let savepoint_on_unique_rules tx rules f =
  match rules with
  | [] -> f tx
  | _ ->
      Camavel_db.Tx.savepoint tx (fun sp_tx ->
          try f sp_tx
          with Camavel_db.Error.Db_error { caqti_error; cause; _ } as exn -> (
            match
              List.find_opt
                (fun r ->
                  let sqlite_columns =
                    match r.sqlite_columns with [] -> None | cols -> Some cols
                  in
                  Camavel_db.Tx.matches_unique ?sqlite_columns
                    ~constraint_:r.constraint_ ~cause caqti_error)
                rules
            with
            | Some r -> Error (Field_errors.singleton r.field r.message)
            | None -> raise exn))

module Syntax = struct
  let ( let+ ) v f = map f v
  let ( and+ ) a b = both a b
end
