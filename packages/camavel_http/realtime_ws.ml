(* MIT License. Pure-OCaml RFC 6455 WebSocket handshake and frame codec. *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong
type close_code = int

type frame = {
  fin : bool;
  opcode : opcode;
  masked : bool;
  mask_key : string option;
  payload : string;
}

type handshake_error =
  | Not_get_method
  | Missing_upgrade_headers
  | Unsupported_version of string
  | Invalid_websocket_key
  | Missing_origin
  | Forbidden_origin of { observed : string; allowed : string list }

let ws_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let compute_accept_key key =
  let digest = Digestif.SHA1.(digest_string (key ^ ws_guid) |> to_raw_string) in
  Base64.encode_string digest

let normalize_origin raw =
  let trimmed = String.trim raw in
  let low = String.lowercase_ascii trimmed in
  if String.length trimmed = 0 || String.equal low "null" then None
  else
    let uri = Uri.of_string trimmed in
    match (Uri.scheme uri, Uri.host uri) with
    | Some scheme, Some host when String.length host > 0 ->
        let s = String.lowercase_ascii scheme in
        if s <> "http" && s <> "https" then None
        else if
          Option.is_some (Uri.userinfo uri)
          || Option.is_some (Uri.verbatim_query uri)
          || Option.is_some (Uri.fragment uri)
        then None
        else
          let path = Uri.path uri in
          if path <> "" && path <> "/" then None
          else
            let h = String.lowercase_ascii host in
            let host_formatted =
              if String.contains h ':' && not (String.starts_with ~prefix:"[" h)
              then "[" ^ h ^ "]"
              else h
            in
            let port_part =
              match Uri.port uri with
              | None -> ""
              | Some 80 when s = "http" -> ""
              | Some 443 when s = "https" -> ""
              | Some p -> ":" ^ string_of_int p
            in
            Some (s ^ "://" ^ host_formatted ^ port_part)
    | _ -> None

let effective_request_origin ~trusted_proxies req =
  let resolved =
    match Request.attr Trusted_proxy.attr_key req with
    | Some r -> r
    | None -> Trusted_proxy.resolve trusted_proxies req
  in
  let scheme = Trusted_proxy.scheme_to_string resolved.scheme in
  let host_opt =
    match resolved.forwarded_host with
    | Some h when String.length (String.trim h) > 0 -> Some (String.trim h)
    | _ -> Request.header req "Host"
  in
  match host_opt with
  | None -> None
  | Some host_header -> normalize_origin (scheme ^ "://" ^ host_header)

let validate_origin ~trusted_proxies ~allowed_origins req =
  let normalized_allowed =
    match allowed_origins with
    | [] -> (
        match effective_request_origin ~trusted_proxies req with
        | Some o -> [ o ]
        | None -> [])
    | entries -> List.filter_map normalize_origin entries
  in
  match Request.header req "Origin" with
  | None -> Error Missing_origin
  | Some raw_origin -> (
      let observed = String.trim raw_origin in
      match normalize_origin observed with
      | None ->
          Error (Forbidden_origin { observed; allowed = normalized_allowed })
      | Some norm_obs ->
          if List.exists (String.equal norm_obs) normalized_allowed then
            Ok norm_obs
          else
            Error
              (Forbidden_origin
                 { observed = norm_obs; allowed = normalized_allowed }))

let header_has_token req header_name token =
  let needle = String.lowercase_ascii token in
  Headers.get_all (Request.headers req) header_name
  |> List.exists (fun value ->
      String.split_on_char ',' value
      |> List.exists (fun part ->
          String.equal (String.lowercase_ascii (String.trim part)) needle))

let is_valid_ws_key key =
  let trimmed = String.trim key in
  if String.length trimmed <> 24 then false
  else
    match Base64.decode ~pad:true trimmed with
    | Ok decoded -> String.length decoded = 16
    | Error _ -> false

let validate_handshake ~trusted_proxies ~allowed_origins req =
  if Request.meth req <> Method.GET then Error Not_get_method
  else if
    not
      (header_has_token req "Connection" "upgrade"
      && header_has_token req "Upgrade" "websocket")
  then Error Missing_upgrade_headers
  else
    match Request.header req "Sec-WebSocket-Version" with
    | None -> Error Missing_upgrade_headers
    | Some ver when not (String.equal (String.trim ver) "13") ->
        Error (Unsupported_version (String.trim ver))
    | Some _ -> (
        match Request.header req "Sec-WebSocket-Key" with
        | None -> Error Invalid_websocket_key
        | Some key when not (is_valid_ws_key key) -> Error Invalid_websocket_key
        | Some key -> (
            match validate_origin ~trusted_proxies ~allowed_origins req with
            | Error _ as err -> err
            | Ok _ -> Ok (compute_accept_key (String.trim key))))

let opcode_to_int = function
  | Continuation -> 0x0
  | Text -> 0x1
  | Binary -> 0x2
  | Close -> 0x8
  | Ping -> 0x9
  | Pong -> 0xA

let opcode_of_int = function
  | 0x0 -> Some Continuation
  | 0x1 -> Some Text
  | 0x2 -> Some Binary
  | 0x8 -> Some Close
  | 0x9 -> Some Ping
  | 0xA -> Some Pong
  | _ -> None

let is_control_opcode = function Close | Ping | Pong -> true | _ -> false

let xor_mask ~mask_key payload =
  let len = String.length payload in
  let out = Bytes.create len in
  for i = 0 to len - 1 do
    let b = Char.code payload.[i] lxor Char.code mask_key.[i land 3] in
    Bytes.unsafe_set out i (Char.unsafe_chr b)
  done;
  Bytes.unsafe_to_string out

let encode_frame (f : frame) =
  let payload_len = String.length f.payload in
  if is_control_opcode f.opcode && ((not f.fin) || payload_len > 125) then
    invalid_arg
      "Camavel_http.Realtime.Ws.encode_frame: control frames must be final and \
       <= 125 bytes";
  let mask_key_opt =
    if f.masked then
      match f.mask_key with
      | Some k when String.length k = 4 -> Some k
      | _ ->
          invalid_arg
            "Camavel_http.Realtime.Ws.encode_frame: masked frame requires a \
             4-byte mask_key"
    else None
  in
  let buf = Buffer.create (payload_len + 14) in
  let b0 = (if f.fin then 0x80 else 0) lor opcode_to_int f.opcode in
  Buffer.add_char buf (Char.unsafe_chr b0);
  let mask_bit = if f.masked then 0x80 else 0 in
  if payload_len < 126 then
    Buffer.add_char buf (Char.unsafe_chr (mask_bit lor payload_len))
  else if payload_len <= 65_535 then (
    Buffer.add_char buf (Char.unsafe_chr (mask_bit lor 126));
    Buffer.add_char buf (Char.unsafe_chr ((payload_len lsr 8) land 0xff));
    Buffer.add_char buf (Char.unsafe_chr (payload_len land 0xff)))
  else (
    Buffer.add_char buf (Char.unsafe_chr (mask_bit lor 127));
    let len64 = Int64.of_int payload_len in
    for shift = 7 downto 0 do
      let byte =
        Int64.(to_int (logand (shift_right_logical len64 (shift * 8)) 0xffL))
      in
      Buffer.add_char buf (Char.unsafe_chr byte)
    done);
  (match mask_key_opt with
  | None -> Buffer.add_string buf f.payload
  | Some mk ->
      Buffer.add_string buf mk;
      Buffer.add_string buf (xor_mask ~mask_key:mk f.payload));
  Buffer.contents buf

let read_exact_opt reader n =
  try
    if n <= 16384 then Ok (Eio.Buf_read.take n reader)
    else
      let buf = Buffer.create 16384 in
      let rec loop left =
        if left = 0 then Ok (Buffer.contents buf)
        else
          let amount = min left 16384 in
          Buffer.add_string buf (Eio.Buf_read.take amount reader);
          loop (left - amount)
      in
      loop n
  with
  | End_of_file -> Error `Eof
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> Error `Eof

let read_frame ~max_payload_bytes reader =
  if max_payload_bytes < 0 then
    invalid_arg
      "Camavel_http.Realtime.Ws.read_frame: max_payload_bytes must be >= 0";
  match read_exact_opt reader 2 with
  | Error `Eof -> Error `Eof
  | Ok hdr -> (
      let b0 = Char.code hdr.[0] in
      let b1 = Char.code hdr.[1] in
      let fin = b0 land 0x80 <> 0 in
      let rsv = b0 land 0x70 <> 0 in
      let masked = b1 land 0x80 <> 0 in
      let len7 = b1 land 0x7f in
      if rsv then Error (`Protocol_error "non-zero RSV bits")
      else
        match opcode_of_int (b0 land 0x0f) with
        | None ->
            Error
              (`Protocol_error
                 (Printf.sprintf "unsupported opcode 0x%x" (b0 land 0x0f)))
        | Some opcode -> (
            if is_control_opcode opcode && ((not fin) || len7 > 125) then
              Error
                (`Protocol_error
                   "control frame must not be fragmented or exceed 125 bytes")
            else
              let len64_res =
                if len7 < 126 then Ok (Int64.of_int len7)
                else if len7 = 126 then
                  match read_exact_opt reader 2 with
                  | Error `Eof -> Error `Eof
                  | Ok ext ->
                      let n = (Char.code ext.[0] lsl 8) lor Char.code ext.[1] in
                      Ok (Int64.of_int n)
                else
                  match read_exact_opt reader 8 with
                  | Error `Eof -> Error `Eof
                  | Ok ext ->
                      if Char.code ext.[0] land 0x80 <> 0 then
                        Error
                          (`Protocol_error
                             "64-bit payload length must have MSB = 0")
                      else
                        let acc = ref 0L in
                        for i = 0 to 7 do
                          acc :=
                            Int64.(
                              logor (shift_left !acc 8)
                                (of_int (Char.code ext.[i])))
                        done;
                        Ok !acc
              in
              match len64_res with
              | Error _ as err -> err
              | Ok len64 -> (
                  if Int64.compare len64 (Int64.of_int max_payload_bytes) > 0
                  then
                    let reported =
                      if Int64.compare len64 (Int64.of_int max_int) > 0 then
                        max_int
                      else Int64.to_int len64
                    in
                    Error (`Message_too_big reported)
                  else
                    let payload_len = Int64.to_int len64 in
                    let mask_res =
                      if masked then
                        match read_exact_opt reader 4 with
                        | Error `Eof -> Error `Eof
                        | Ok mk -> Ok (Some mk)
                      else Ok None
                    in
                    match mask_res with
                    | Error _ as err -> err
                    | Ok mask_key -> (
                        match read_exact_opt reader payload_len with
                        | Error `Eof -> Error `Eof
                        | Ok raw_payload ->
                            let payload =
                              match mask_key with
                              | None -> raw_payload
                              | Some mk -> xor_mask ~mask_key:mk raw_payload
                            in
                            Ok { fin; opcode; masked; mask_key; payload }))))

let encode_close ?(reason = "") code =
  let max_reason = 123 in
  let trimmed_reason =
    if String.length reason <= max_reason then reason
    else String.sub reason 0 max_reason
  in
  let payload = Bytes.create (2 + String.length trimmed_reason) in
  Bytes.set payload 0 (Char.unsafe_chr ((code lsr 8) land 0xff));
  Bytes.set payload 1 (Char.unsafe_chr (code land 0xff));
  Bytes.blit_string trimmed_reason 0 payload 2 (String.length trimmed_reason);
  encode_frame
    {
      fin = true;
      opcode = Close;
      masked = false;
      mask_key = None;
      payload = Bytes.unsafe_to_string payload;
    }

let is_valid_utf8 = String.is_valid_utf_8
