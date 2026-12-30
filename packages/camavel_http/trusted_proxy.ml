(* MIT License. CIDR reverse-proxy trust ruleset and right-to-left X-Forwarded-* resolution. *)

type scheme = Http | Https

let scheme_to_string = function Http -> "http" | Https -> "https"

type parse_error = { token : string; reason : string }

type t = {
  v4 : Ipaddr.V4.Prefix.t list;
  v6 : Ipaddr.V6.Prefix.t list;
  trust_unix : bool;
}

type resolved = {
  peer_ip : Ipaddr.t option;
  peer_trusted : bool;
  client_ip : string;
  client_ip_parsed : Ipaddr.t option;
  scheme : scheme;
  forwarded_host : string option;
}

let v4_mapped_prefix = Ipaddr.V6.Prefix.of_string_exn "::ffff:0:0/96"

let normalize_ip = function
  | Ipaddr.V4 _ as ip -> ip
  | Ipaddr.V6 v6 as ip ->
      if Ipaddr.V6.Prefix.mem v6 v4_mapped_prefix then
        let _, _, _, lo = Ipaddr.V6.to_int32 v6 in
        Ipaddr.V4 (Ipaddr.V4.of_int32 lo)
      else ip

let none = { v4 = []; v6 = []; trust_unix = false }

let loopback_only =
  {
    v4 = [ Ipaddr.V4.Prefix.of_string_exn "127.0.0.0/8" ];
    v6 = [ Ipaddr.V6.Prefix.of_string_exn "::1/128" ];
    trust_unix = true;
  }

let is_empty t = t.v4 = [] && t.v6 = [] && not t.trust_unix

let canonical_v4_prefix p =
  Ipaddr.V4.Prefix.make (Ipaddr.V4.Prefix.bits p) (Ipaddr.V4.Prefix.network p)

let canonical_v6_prefix p =
  Ipaddr.V6.Prefix.make (Ipaddr.V6.Prefix.bits p) (Ipaddr.V6.Prefix.network p)

let dedup_sort cmp xs = List.sort_uniq cmp xs

let parse_csv raw =
  let trimmed_all = String.trim raw in
  if trimmed_all = "" then Ok none
  else
    let parts = String.split_on_char ',' trimmed_all in
    let v4_acc = ref [] in
    let v6_acc = ref [] in
    let trust_unix = ref false in
    let errors_rev = ref [] in
    List.iter
      (fun raw_tok ->
        let tok = String.trim raw_tok in
        if tok = "" then
          errors_rev :=
            { token = ""; reason = "empty trusted proxy entry" } :: !errors_rev
        else if String.equal (String.lowercase_ascii tok) "unix" then
          trust_unix := true
        else if String.contains tok '/' then
          match Ipaddr.V4.Prefix.of_string tok with
          | Ok p -> v4_acc := canonical_v4_prefix p :: !v4_acc
          | Error _ -> (
              match Ipaddr.V6.Prefix.of_string tok with
              | Ok p ->
                  let p = canonical_v6_prefix p in
                  let bits = Ipaddr.V6.Prefix.bits p in
                  let net = Ipaddr.V6.Prefix.network p in
                  if bits >= 96 && Ipaddr.V6.Prefix.mem net v4_mapped_prefix
                  then
                    let _, _, _, lo = Ipaddr.V6.to_int32 net in
                    let v4_p =
                      Ipaddr.V4.Prefix.make (bits - 96) (Ipaddr.V4.of_int32 lo)
                      |> canonical_v4_prefix
                    in
                    v4_acc := v4_p :: !v4_acc
                  else v6_acc := p :: !v6_acc
              | Error _ ->
                  errors_rev :=
                    { token = tok; reason = "invalid IPv4 or IPv6 CIDR prefix" }
                    :: !errors_rev)
        else
          match Ipaddr.V4.of_string tok with
          | Ok ip -> v4_acc := Ipaddr.V4.Prefix.of_addr ip :: !v4_acc
          | Error _ -> (
              match Ipaddr.V6.of_string tok with
              | Ok ip -> (
                  match normalize_ip (Ipaddr.V6 ip) with
                  | Ipaddr.V4 v4 ->
                      v4_acc := Ipaddr.V4.Prefix.of_addr v4 :: !v4_acc
                  | Ipaddr.V6 v6 ->
                      v6_acc := Ipaddr.V6.Prefix.of_addr v6 :: !v6_acc)
              | Error _ ->
                  errors_rev :=
                    {
                      token = tok;
                      reason =
                        "expected IPv4/IPv6 address, CIDR prefix, or \"unix\"";
                    }
                    :: !errors_rev))
      parts;
    match List.rev !errors_rev with
    | [] ->
        let v4 = dedup_sort Ipaddr.V4.Prefix.compare !v4_acc in
        let v6 = dedup_sort Ipaddr.V6.Prefix.compare !v6_acc in
        Ok { v4; v6; trust_unix = !trust_unix }
    | errs -> Error errs

let to_canonical_strings t =
  let v4s = List.map Ipaddr.V4.Prefix.to_string t.v4 in
  let v6s = List.map Ipaddr.V6.Prefix.to_string t.v6 in
  let unix_s = if t.trust_unix then [ "unix" ] else [] in
  List.sort_uniq String.compare (v4s @ v6s @ unix_s)

let is_valid_port_str s =
  let len = String.length s in
  if len = 0 || len > 5 then false
  else
    let all_digits = ref true in
    for i = 0 to len - 1 do
      match s.[i] with '0' .. '9' -> () | _ -> all_digits := false
    done;
    if not !all_digits then false
    else
      match int_of_string_opt s with
      | Some p -> p >= 0 && p <= 65535
      | None -> false

let parse_peer_addr raw =
  let trimmed = String.trim raw in
  if trimmed = "" then `Unknown
  else
    let low = String.lowercase_ascii trimmed in
    if String.equal low "unix" || String.starts_with ~prefix:"unix:" low then
      `Unix
    else
      let stripped =
        if String.starts_with ~prefix:"tcp:" low then
          String.trim (String.sub trimmed 4 (String.length trimmed - 4))
        else trimmed
      in
      let len = String.length stripped in
      if len = 0 then `Unknown
      else if stripped.[0] = '[' then
        match String.index_opt stripped ']' with
        | None -> `Unknown
        | Some close_idx -> (
            let inside = String.sub stripped 1 (close_idx - 1) in
            let rest =
              String.sub stripped (close_idx + 1) (len - close_idx - 1)
            in
            let port_ok =
              rest = ""
              || String.length rest >= 2
                 && rest.[0] = ':'
                 && is_valid_port_str
                      (String.sub rest 1 (String.length rest - 1))
            in
            if not port_ok then `Unknown
            else
              match Ipaddr.of_string inside with
              | Ok ip -> `Ip (normalize_ip ip)
              | Error _ -> `Unknown)
      else
        match Ipaddr.of_string stripped with
        | Ok ip -> `Ip (normalize_ip ip)
        | Error _ -> (
            (* Handle ipv4:port when there is a single ':' *)
            match
              (String.index_opt stripped ':', String.rindex_opt stripped ':')
            with
            | Some first_c, Some last_c when first_c = last_c ->
                let host = String.sub stripped 0 first_c in
                let port =
                  String.sub stripped (first_c + 1) (len - first_c - 1)
                in
                if is_valid_port_str port then
                  match Ipaddr.V4.of_string host with
                  | Ok v4 -> `Ip (Ipaddr.V4 v4)
                  | Error _ -> `Unknown
                else `Unknown
            | _ -> `Unknown)

let is_trusted_ip t ip =
  match normalize_ip ip with
  | Ipaddr.V4 v4 -> List.exists (Ipaddr.V4.Prefix.mem v4) t.v4
  | Ipaddr.V6 v6 -> List.exists (Ipaddr.V6.Prefix.mem v6) t.v6

let is_trusted_peer t raw =
  match parse_peer_addr raw with
  | `Ip ip -> is_trusted_ip t ip
  | `Unix -> t.trust_unix
  | `Unknown -> false

let parse_xff_token raw =
  let tok = String.trim raw in
  if tok = "" then None
  else
    match Ipaddr.of_string tok with
    | Ok ip -> Some (normalize_ip ip)
    | Error _ -> (
        (* Also tolerate bracketed [ipv6]:port or ipv4:port if emitted by a proxy *)
        match parse_peer_addr tok with
        | `Ip ip -> Some ip
        | `Unix | `Unknown -> None)

let header_csv_tokens req name =
  Headers.get_all (Request.headers req) name
  |> List.concat_map (fun v -> String.split_on_char ',' v)
  |> List.map String.trim
  |> List.filter (fun s -> s <> "")

let is_valid_host_token s =
  let len = String.length s in
  if len = 0 || len > 255 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let c = s.[i] in
      let code = Char.code c in
      if code <= 0x20 || code >= 0x7f || c = '/' || c = '\\' || c = '@' then
        ok := false
    done;
    !ok

let last_opt = function
  | [] -> None
  | xs -> Some (List.nth xs (List.length xs - 1))

let resolve t req =
  let raw_peer = Request.client_addr req in
  let parsed_peer = parse_peer_addr raw_peer in
  let peer_ip = match parsed_peer with `Ip ip -> Some ip | _ -> None in
  let peer_display =
    match peer_ip with
    | Some ip -> Ipaddr.to_string ip
    | None -> String.trim raw_peer
  in
  let peer_trusted =
    match parsed_peer with
    | `Ip ip -> is_trusted_ip t ip
    | `Unix -> t.trust_unix
    | `Unknown -> false
  in
  let direct_secure = Request.is_secure req in
  if not peer_trusted then
    {
      peer_ip;
      peer_trusted = false;
      client_ip = peer_display;
      client_ip_parsed = peer_ip;
      scheme = (if direct_secure then Https else Http);
      forwarded_host = None;
    }
  else
    let xff_tokens = header_csv_tokens req "X-Forwarded-For" in
    let rec walk_rtl last_trusted = function
      | [] -> last_trusted
      | tok :: rest -> (
          match parse_xff_token tok with
          | None -> last_trusted
          | Some ip ->
              if is_trusted_ip t ip then walk_rtl (Some ip) rest else Some ip)
    in
    let selected_ip = walk_rtl None (List.rev xff_tokens) in
    let client_ip, client_ip_parsed =
      match selected_ip with
      | Some ip -> (Ipaddr.to_string ip, Some ip)
      | None -> (peer_display, peer_ip)
    in
    let scheme =
      if direct_secure then Https
      else
        match last_opt (header_csv_tokens req "X-Forwarded-Proto") with
        | Some proto when String.equal (String.lowercase_ascii proto) "https" ->
            Https
        | _ -> Http
    in
    let forwarded_host =
      match last_opt (header_csv_tokens req "X-Forwarded-Host") with
      | Some host when is_valid_host_token host -> Some host
      | _ -> None
    in
    {
      peer_ip;
      peer_trusted = true;
      client_ip;
      client_ip_parsed;
      scheme;
      forwarded_host;
    }

let attr_key : resolved Request.Attr.key =
  Request.Attr.create_key ~name:"camavel_http.trusted_proxy.resolved" ()

let middleware t next req =
  match Request.attr attr_key req with
  | Some _ -> next req
  | None ->
      let resolved = resolve t req in
      let updated_req =
        req
        |> Request.with_attr attr_key resolved
        |> Request.with_client_addr resolved.client_ip
      in
      next updated_req

let throttle_key addr =
  match parse_peer_addr addr with
  | `Ip ip -> (
      match normalize_ip ip with
      | Ipaddr.V4 v4 -> Ipaddr.V4.to_string v4
      | Ipaddr.V6 v6 -> Ipaddr.V6.Prefix.(to_string (prefix (make 64 v6))))
  | `Unix | `Unknown -> addr

let client_ip req =
  match Request.attr attr_key req with
  | Some r -> r.client_ip
  | None -> (
      match parse_peer_addr (Request.client_addr req) with
      | `Ip ip -> Ipaddr.to_string ip
      | `Unix | `Unknown -> String.trim (Request.client_addr req))

let effective_scheme req =
  if Request.is_secure req then Https
  else match Request.attr attr_key req with Some r -> r.scheme | None -> Http

let is_https req =
  match effective_scheme req with Https -> true | Http -> false

let pp_parse_error fmt e =
  if e.token = "" then Format.pp_print_string fmt e.reason
  else Format.fprintf fmt "%S: %s" e.token e.reason
