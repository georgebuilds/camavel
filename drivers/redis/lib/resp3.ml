(* MIT License. Pure-OCaml streaming RESP3 encoder and decoder. *)

type value =
  | Simple_string of string
  | Simple_error of { code : string; message : string }
  | Integer of int64
  | Bulk_string of string
  | Null
  | Boolean of bool
  | Double of float
  | Big_number of string
  | Bulk_error of { code : string; message : string }
  | Verbatim_string of { format : string; body : string }
  | Array of value list
  | Map of (value * value) list
  | Set of value list
  | Push of value list

type parse_error =
  | Unexpected_eof
  | Protocol_error of string
  | Depth_limit_exceeded of int
  | Bulk_limit_exceeded of int

let default_max_depth = 32
let default_max_bulk_bytes = 16_777_216

let split_error_code raw =
  match String.index_opt raw ' ' with
  | None -> (raw, "")
  | Some idx ->
      ( String.sub raw 0 idx,
        String.sub raw (idx + 1) (String.length raw - idx - 1) )

let encode_bulk_to buf s =
  Buffer.add_char buf '$';
  Buffer.add_string buf (string_of_int (String.length s));
  Buffer.add_string buf "\r\n";
  Buffer.add_string buf s;
  Buffer.add_string buf "\r\n"

let encode_command args =
  let buf = Buffer.create 128 in
  Buffer.add_char buf '*';
  Buffer.add_string buf (string_of_int (List.length args));
  Buffer.add_string buf "\r\n";
  List.iter (encode_bulk_to buf) args;
  Buffer.contents buf

let format_double f =
  if Float.is_nan f then "nan"
  else if Float.is_infinite f then if f > 0.0 then "inf" else "-inf"
  else Printf.sprintf "%.17g" f

let rec encode_value_to buf = function
  | Simple_string s ->
      Buffer.add_char buf '+';
      Buffer.add_string buf s;
      Buffer.add_string buf "\r\n"
  | Simple_error { code; message } ->
      Buffer.add_char buf '-';
      Buffer.add_string buf code;
      if String.length message > 0 then (
        Buffer.add_char buf ' ';
        Buffer.add_string buf message);
      Buffer.add_string buf "\r\n"
  | Integer n ->
      Buffer.add_char buf ':';
      Buffer.add_string buf (Int64.to_string n);
      Buffer.add_string buf "\r\n"
  | Bulk_string s -> encode_bulk_to buf s
  | Null -> Buffer.add_string buf "_\r\n"
  | Boolean b -> Buffer.add_string buf (if b then "#t\r\n" else "#f\r\n")
  | Double f ->
      Buffer.add_char buf ',';
      Buffer.add_string buf (format_double f);
      Buffer.add_string buf "\r\n"
  | Big_number s ->
      Buffer.add_char buf '(';
      Buffer.add_string buf s;
      Buffer.add_string buf "\r\n"
  | Bulk_error { code; message } ->
      let payload =
        if String.length message > 0 then code ^ " " ^ message else code
      in
      Buffer.add_char buf '!';
      Buffer.add_string buf (string_of_int (String.length payload));
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf payload;
      Buffer.add_string buf "\r\n"
  | Verbatim_string { format; body } ->
      let fmt3 =
        if String.length format = 3 then format
        else invalid_arg "Resp3.encode_value: verbatim format must be 3 bytes"
      in
      let payload = fmt3 ^ ":" ^ body in
      Buffer.add_char buf '=';
      Buffer.add_string buf (string_of_int (String.length payload));
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf payload;
      Buffer.add_string buf "\r\n"
  | Array items ->
      Buffer.add_char buf '*';
      Buffer.add_string buf (string_of_int (List.length items));
      Buffer.add_string buf "\r\n";
      List.iter (encode_value_to buf) items
  | Map pairs ->
      Buffer.add_char buf '%';
      Buffer.add_string buf (string_of_int (List.length pairs));
      Buffer.add_string buf "\r\n";
      List.iter
        (fun (k, v) ->
          encode_value_to buf k;
          encode_value_to buf v)
        pairs
  | Set items ->
      Buffer.add_char buf '~';
      Buffer.add_string buf (string_of_int (List.length items));
      Buffer.add_string buf "\r\n";
      List.iter (encode_value_to buf) items
  | Push items ->
      Buffer.add_char buf '>';
      Buffer.add_string buf (string_of_int (List.length items));
      Buffer.add_string buf "\r\n";
      List.iter (encode_value_to buf) items

let encode_value v =
  let buf = Buffer.create 64 in
  encode_value_to buf v;
  Buffer.contents buf

let read_crlf_line reader =
  try
    let line = Eio.Buf_read.line reader in
    Ok line
  with
  | End_of_file -> Error Unexpected_eof
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> Error Unexpected_eof

let read_exact_bytes reader n =
  try Ok (Eio.Buf_read.take n reader) with
  | End_of_file -> Error Unexpected_eof
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> Error Unexpected_eof

let expect_crlf reader =
  match read_exact_bytes reader 2 with
  | Ok "\r\n" -> Ok ()
  | Ok _ -> Error (Protocol_error "Expected CRLF after RESP3 bulk payload")
  | Error _ as err -> err

let parse_int_line s =
  match int_of_string_opt (String.trim s) with
  | Some n -> Ok n
  | None -> Error (Protocol_error (Printf.sprintf "Invalid RESP integer %S" s))

let read_value ?(max_depth = default_max_depth)
    ?(max_bulk_bytes = default_max_bulk_bytes) reader =
  let rec loop depth =
    if depth > max_depth then Error (Depth_limit_exceeded max_depth)
    else
      match read_crlf_line reader with
      | Error _ as err -> err
      | Ok line -> (
          if String.length line = 0 then
            Error (Protocol_error "Empty RESP3 prefix line")
          else
            let prefix = line.[0] in
            let rest = String.sub line 1 (String.length line - 1) in
            match prefix with
            | '+' -> Ok (Simple_string rest)
            | '-' ->
                let code, message = split_error_code rest in
                Ok (Simple_error { code; message })
            | ':' -> (
                match Int64.of_string_opt (String.trim rest) with
                | Some n -> Ok (Integer n)
                | None ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Invalid RESP3 int64 %S" rest)))
            | '$' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok -1 -> Ok Null
                | Ok n when n < -1 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP bulk length %d" n))
                | Ok n when n > max_bulk_bytes -> Error (Bulk_limit_exceeded n)
                | Ok n -> (
                    match read_exact_bytes reader n with
                    | Error _ as err -> err
                    | Ok payload -> (
                        match expect_crlf reader with
                        | Error _ as err -> err
                        | Ok () -> Ok (Bulk_string payload))))
            | '_' ->
                if String.length rest = 0 then Ok Null
                else Error (Protocol_error "Trailing data in RESP3 null")
            | '#' -> (
                match rest with
                | "t" -> Ok (Boolean true)
                | "f" -> Ok (Boolean false)
                | _ ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Invalid RESP3 boolean %S" rest)))
            | ',' -> (
                match String.lowercase_ascii (String.trim rest) with
                | "inf" -> Ok (Double Float.infinity)
                | "-inf" -> Ok (Double Float.neg_infinity)
                | "nan" -> Ok (Double Float.nan)
                | s -> (
                    match Float.of_string_opt s with
                    | Some f -> Ok (Double f)
                    | None ->
                        Error
                          (Protocol_error
                             (Printf.sprintf "Invalid RESP3 double %S" rest))))
            | '(' -> Ok (Big_number rest)
            | '!' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 0 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP3 bulk error length %d" n))
                | Ok n when n > max_bulk_bytes -> Error (Bulk_limit_exceeded n)
                | Ok n -> (
                    match read_exact_bytes reader n with
                    | Error _ as err -> err
                    | Ok payload -> (
                        match expect_crlf reader with
                        | Error _ as err -> err
                        | Ok () ->
                            let code, message = split_error_code payload in
                            Ok (Bulk_error { code; message }))))
            | '=' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 4 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf
                            "Verbatim string length %d shorter than 4-byte \
                             header"
                            n))
                | Ok n when n > max_bulk_bytes -> Error (Bulk_limit_exceeded n)
                | Ok n -> (
                    match read_exact_bytes reader n with
                    | Error _ as err -> err
                    | Ok payload -> (
                        match expect_crlf reader with
                        | Error _ as err -> err
                        | Ok () ->
                            if payload.[3] <> ':' then
                              Error
                                (Protocol_error
                                   "Verbatim string missing ':' delimiter at \
                                    offset 3")
                            else
                              let format = String.sub payload 0 3 in
                              let body = String.sub payload 4 (n - 4) in
                              Ok (Verbatim_string { format; body }))))
            | '*' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok -1 -> Ok Null
                | Ok n when n < -1 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP array length %d" n))
                | Ok n ->
                    read_list (depth + 1) n []
                    |> Result.map (fun xs -> Array xs))
            | '~' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 0 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP3 set length %d" n))
                | Ok n ->
                    read_list (depth + 1) n [] |> Result.map (fun xs -> Set xs))
            | '>' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 0 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP3 push length %d" n))
                | Ok n ->
                    read_list (depth + 1) n [] |> Result.map (fun xs -> Push xs)
                )
            | '%' -> (
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 0 ->
                    Error
                      (Protocol_error
                         (Printf.sprintf "Negative RESP3 map length %d" n))
                | Ok n ->
                    read_pairs (depth + 1) n [] |> Result.map (fun xs -> Map xs)
                )
            | '|' -> (
                (* RESP3 attributes prefix: skip attribute map and return the actual following value *)
                match parse_int_line rest with
                | Error _ as err -> err
                | Ok n when n < 0 ->
                    Error (Protocol_error "Negative RESP3 attribute length")
                | Ok n -> (
                    match read_pairs (depth + 1) n [] with
                    | Error _ as err -> err
                    | Ok _attrs -> loop depth))
            | other ->
                Error
                  (Protocol_error
                     (Printf.sprintf "Unsupported RESP3 prefix byte %C" other)))
  and read_list depth remaining acc =
    if remaining = 0 then Ok (List.rev acc)
    else
      match loop depth with
      | Error _ as err -> err
      | Ok item -> read_list depth (remaining - 1) (item :: acc)
  and read_pairs depth remaining acc =
    if remaining = 0 then Ok (List.rev acc)
    else
      match loop depth with
      | Error _ as err -> err
      | Ok k -> (
          match loop depth with
          | Error _ as err -> err
          | Ok v -> read_pairs depth (remaining - 1) ((k, v) :: acc))
  in
  loop 0

let rec equal a b =
  match (a, b) with
  | Simple_string x, Simple_string y -> String.equal x y
  | Simple_error x, Simple_error y ->
      String.equal x.code y.code && String.equal x.message y.message
  | Integer x, Integer y -> Int64.equal x y
  | Bulk_string x, Bulk_string y -> String.equal x y
  | Null, Null -> true
  | Boolean x, Boolean y -> Bool.equal x y
  | Double x, Double y -> (Float.is_nan x && Float.is_nan y) || Float.equal x y
  | Big_number x, Big_number y -> String.equal x y
  | Bulk_error x, Bulk_error y ->
      String.equal x.code y.code && String.equal x.message y.message
  | Verbatim_string x, Verbatim_string y ->
      String.equal x.format y.format && String.equal x.body y.body
  | Array xs, Array ys | Set xs, Set ys | Push xs, Push ys ->
      List.length xs = List.length ys && List.for_all2 equal xs ys
  | Map xs, Map ys ->
      List.length xs = List.length ys
      && List.for_all2
           (fun (k1, v1) (k2, v2) -> equal k1 k2 && equal v1 v2)
           xs ys
  | _ -> false

let rec pp fmt = function
  | Simple_string s -> Format.fprintf fmt "+%S" s
  | Simple_error { code; message } -> Format.fprintf fmt "-%s %S" code message
  | Integer n -> Format.fprintf fmt ":%Ld" n
  | Bulk_string s -> Format.fprintf fmt "$%S" s
  | Null -> Format.pp_print_string fmt "null"
  | Boolean b -> Format.fprintf fmt "#%b" b
  | Double f -> Format.fprintf fmt ",%s" (format_double f)
  | Big_number s -> Format.fprintf fmt "(%s" s
  | Bulk_error { code; message } -> Format.fprintf fmt "!%s %S" code message
  | Verbatim_string { format; body } -> Format.fprintf fmt "=%s:%S" format body
  | Array xs ->
      Format.fprintf fmt "[%a]"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.pp_print_string f "; ")
           pp)
        xs
  | Set xs ->
      Format.fprintf fmt "~{%a}"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.pp_print_string f "; ")
           pp)
        xs
  | Push xs ->
      Format.fprintf fmt ">[%a]"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.pp_print_string f "; ")
           pp)
        xs
  | Map pairs ->
      Format.fprintf fmt "{%a}"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.pp_print_string f "; ")
           (fun f (k, v) -> Format.fprintf f "%a => %a" pp k pp v))
        pairs

let pp_parse_error fmt = function
  | Unexpected_eof -> Format.pp_print_string fmt "Unexpected EOF reading RESP3"
  | Protocol_error msg -> Format.fprintf fmt "RESP3 protocol error: %s" msg
  | Depth_limit_exceeded n ->
      Format.fprintf fmt "RESP3 nesting depth limit (%d) exceeded" n
  | Bulk_limit_exceeded n ->
      Format.fprintf fmt "RESP3 bulk payload size (%d bytes) exceeds limit" n
