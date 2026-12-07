(* MIT License. Hardened pure-OCaml OCaml-TLS server configuration. *)

type cert_files = { cert_chain_path : string; private_key_path : string }

type config = {
  default_cert : cert_files;
  sni_certs : (string * cert_files) list;
  alpn_protocols : string list;
  handshake_timeout_s : float;
  min_validity_days : int;
}

type error =
  | File_unreadable of { path : string; reason : string }
  | Invalid_cert_pem of { path : string; reason : string }
  | Empty_cert_chain of { path : string }
  | Invalid_key_pem of { path : string; reason : string }
  | Key_cert_mismatch of { cert_path : string; key_path : string }
  | Certificate_expired of { cert_path : string; not_after : Ptime.t }
  | Certificate_not_yet_valid of { cert_path : string; not_before : Ptime.t }
  | Invalid_sni_hostname of string
  | Tls_config_error of string

let pp_error fmt = function
  | File_unreadable { path; reason } ->
      Format.fprintf fmt "Unable to read TLS file %S: %s" path reason
  | Invalid_cert_pem { path; reason } ->
      Format.fprintf fmt "Invalid certificate PEM at %S: %s" path reason
  | Empty_cert_chain { path } ->
      Format.fprintf fmt "Certificate chain at %S contains zero certificates"
        path
  | Invalid_key_pem { path; reason } ->
      Format.fprintf fmt "Invalid private key PEM at %S: %s" path reason
  | Key_cert_mismatch { cert_path; key_path } ->
      Format.fprintf fmt
        "Private key at %S does not match leaf certificate at %S" key_path
        cert_path
  | Certificate_expired { cert_path; not_after } ->
      Format.fprintf fmt "Certificate at %S expired at %s" cert_path
        (Ptime.to_rfc3339 ~tz_offset_s:0 not_after)
  | Certificate_not_yet_valid { cert_path; not_before } ->
      Format.fprintf fmt "Certificate at %S is not valid until %s" cert_path
        (Ptime.to_rfc3339 ~tz_offset_s:0 not_before)
  | Invalid_sni_hostname host ->
      Format.fprintf fmt "Invalid SNI hostname %S" host
  | Tls_config_error msg ->
      Format.fprintf fmt "TLS server configuration error: %s" msg

let error_to_string e = Format.asprintf "%a" pp_error e
let rng_initialized = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_initialized false true then
    Mirage_crypto_rng_unix.use_default ()

let allowed_ciphers : Tls.Ciphersuite.ciphersuite list =
  [
    (* TLS 1.3 AEAD suites *)
    `AES_256_GCM_SHA384;
    `AES_128_GCM_SHA256;
    `CHACHA20_POLY1305_SHA256;
    (* TLS 1.2 forward-secret AEAD suites *)
    `ECDHE_ECDSA_WITH_AES_256_GCM_SHA384;
    `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256;
    `ECDHE_RSA_WITH_AES_256_GCM_SHA384;
    `ECDHE_RSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256;
    `DHE_RSA_WITH_AES_256_GCM_SHA384;
    `DHE_RSA_WITH_AES_128_GCM_SHA256;
    `DHE_RSA_WITH_CHACHA20_POLY1305_SHA256;
  ]

type loaded_bundle = {
  tls_server : Tls.Config.server;
  leaf_fingerprints : (string * string) list;
  min_not_after : Ptime.t;
}

let hex_of_raw s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let read_file path =
  try Ok (In_channel.with_open_bin path In_channel.input_all)
  with Sys_error reason -> Error (File_unreadable { path; reason })

let load_cert_pair ~now ~require_unexpired (cf : cert_files) =
  match read_file cf.cert_chain_path with
  | Error _ as e -> e
  | Ok cert_pem -> (
      match X509.Certificate.decode_pem_multiple cert_pem with
      | Error (`Msg reason) ->
          Error (Invalid_cert_pem { path = cf.cert_chain_path; reason })
      | Ok [] -> Error (Empty_cert_chain { path = cf.cert_chain_path })
      | Ok (leaf :: _ as chain) -> (
          match read_file cf.private_key_path with
          | Error _ as e -> e
          | Ok key_pem -> (
              match X509.Private_key.decode_pem key_pem with
              | Error (`Msg reason) ->
                  Error (Invalid_key_pem { path = cf.private_key_path; reason })
              | Ok priv_key ->
                  let cert_pub_fp =
                    X509.Public_key.fingerprint ~hash:`SHA256
                      (X509.Certificate.public_key leaf)
                  in
                  let key_pub_fp =
                    X509.Public_key.fingerprint ~hash:`SHA256
                      (X509.Private_key.public priv_key)
                  in
                  if not (Eqaf.equal cert_pub_fp key_pub_fp) then
                    Error
                      (Key_cert_mismatch
                         {
                           cert_path = cf.cert_chain_path;
                           key_path = cf.private_key_path;
                         })
                  else
                    let not_before, not_after =
                      X509.Certificate.validity leaf
                    in
                    if require_unexpired && Ptime.compare not_before now > 0
                    then
                      Error
                        (Certificate_not_yet_valid
                           { cert_path = cf.cert_chain_path; not_before })
                    else if
                      require_unexpired && Ptime.compare not_after now <= 0
                    then
                      Error
                        (Certificate_expired
                           { cert_path = cf.cert_chain_path; not_after })
                    else
                      let leaf_fp =
                        hex_of_raw (X509.Certificate.fingerprint `SHA256 leaf)
                      in
                      Ok ((chain, priv_key), leaf_fp, not_after))))

let validate_sni_host raw =
  let h = String.lowercase_ascii (String.trim raw) in
  if String.length h = 0 then Error (Invalid_sni_hostname raw)
  else
    match Domain_name.of_string h with
    | Error _ -> Error (Invalid_sni_hostname raw)
    | Ok dn -> (
        match Domain_name.host dn with
        | Ok _ -> Ok h
        | Error _ -> Error (Invalid_sni_hostname raw))

let load_bundle ?(now = Ptime_clock.now ()) ?(require_unexpired = true)
    (cfg : config) =
  ensure_rng ();
  match load_cert_pair ~now ~require_unexpired cfg.default_cert with
  | Error _ as e -> e
  | Ok (default_chain, default_fp, default_not_after) -> (
      let rec load_sni chains_acc fps_acc min_na = function
        | [] -> Ok (List.rev chains_acc, List.rev fps_acc, min_na)
        | (raw_host, cf) :: rest -> (
            match validate_sni_host raw_host with
            | Error _ as e -> e
            | Ok host -> (
                match load_cert_pair ~now ~require_unexpired cf with
                | Error _ as e -> e
                | Ok (chain, fp, na) ->
                    let next_min =
                      if Ptime.compare na min_na < 0 then na else min_na
                    in
                    load_sni (chain :: chains_acc) ((host, fp) :: fps_acc)
                      next_min rest))
      in
      match
        load_sni [] [ ("default", default_fp) ] default_not_after cfg.sni_certs
      with
      | Error _ as e -> e
      | Ok (sni_chains, leaf_fingerprints, min_not_after) -> (
          let certificates : Tls.Config.own_cert =
            match sni_chains with
            | [] -> `Single default_chain
            | xs -> `Multiple_default (default_chain, xs)
          in
          let alpn =
            match cfg.alpn_protocols with [] -> [ "http/1.1" ] | xs -> xs
          in
          match
            Tls.Config.server ~version:(`TLS_1_2, `TLS_1_3)
              ~ciphers:allowed_ciphers ~alpn_protocols:alpn ~certificates ()
          with
          | Error (`Msg m) -> Error (Tls_config_error m)
          | Ok tls_server -> Ok { tls_server; leaf_fingerprints; min_not_after }
          ))

let parse_sni_map raw =
  let entries =
    String.split_on_char ',' raw
    |> List.map String.trim
    |> List.filter (fun s -> String.length s > 0)
  in
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | item :: rest -> (
        match String.index_opt item '=' with
        | None ->
            Error
              [
                {
                  Camavel.Config.Boot_error.key = "TLS_SNI_MAP";
                  code = "tls_sni_map_invalid";
                  message =
                    Printf.sprintf
                      "Invalid TLS_SNI_MAP entry %S (expected host=cert:key)."
                      item;
                };
              ]
        | Some eq -> (
            let raw_host = String.sub item 0 eq in
            let paths =
              String.sub item (eq + 1) (String.length item - eq - 1)
            in
            match (validate_sni_host raw_host, String.index_opt paths ':') with
            | Error _, _ ->
                Error
                  [
                    {
                      Camavel.Config.Boot_error.key = "TLS_SNI_MAP";
                      code = "tls_sni_map_invalid";
                      message =
                        Printf.sprintf "Invalid SNI hostname %S in TLS_SNI_MAP."
                          raw_host;
                    };
                  ]
            | _, None ->
                Error
                  [
                    {
                      Camavel.Config.Boot_error.key = "TLS_SNI_MAP";
                      code = "tls_sni_map_invalid";
                      message =
                        Printf.sprintf
                          "Invalid TLS_SNI_MAP entry %S (expected \
                           host=cert:key)."
                          item;
                    };
                  ]
            | Ok host, Some colon ->
                let cert_chain_path = String.trim (String.sub paths 0 colon) in
                let private_key_path =
                  String.trim
                    (String.sub paths (colon + 1)
                       (String.length paths - colon - 1))
                in
                if cert_chain_path = "" || private_key_path = "" then
                  Error
                    [
                      {
                        Camavel.Config.Boot_error.key = "TLS_SNI_MAP";
                        code = "tls_sni_map_invalid";
                        message =
                          Printf.sprintf
                            "Empty cert or key path in TLS_SNI_MAP entry %S."
                            item;
                      };
                    ]
                else
                  loop
                    ((host, { cert_chain_path; private_key_path }) :: acc)
                    rest))
  in
  loop [] entries

let of_env src =
  let cert_opt =
    Camavel.Config.Source.optional_nonempty src ~key:"TLS_CERT_PATH"
  in
  let key_opt =
    Camavel.Config.Source.optional_nonempty src ~key:"TLS_KEY_PATH"
  in
  match (cert_opt, key_opt) with
  | None, None -> Ok None
  | Some _, None ->
      Error
        [
          {
            Camavel.Config.Boot_error.key = "TLS_KEY_PATH";
            code = "tls_config_incomplete";
            message = "TLS_CERT_PATH is set but TLS_KEY_PATH is missing.";
          };
        ]
  | None, Some _ ->
      Error
        [
          {
            Camavel.Config.Boot_error.key = "TLS_CERT_PATH";
            code = "tls_config_incomplete";
            message = "TLS_KEY_PATH is set but TLS_CERT_PATH is missing.";
          };
        ]
  | Some cert_chain_path, Some private_key_path -> (
      let timeout_res =
        match
          Camavel.Config.Source.optional_nonempty src
            ~key:"TLS_HANDSHAKE_TIMEOUT_SECONDS"
        with
        | None -> Ok 10.0
        | Some raw -> (
            match float_of_string_opt raw with
            | Some f when Float.is_finite f && f > 0.0 -> Ok f
            | _ ->
                Error
                  [
                    {
                      Camavel.Config.Boot_error.key =
                        "TLS_HANDSHAKE_TIMEOUT_SECONDS";
                      code = "tls_handshake_timeout_invalid";
                      message =
                        "TLS_HANDSHAKE_TIMEOUT_SECONDS must be a positive \
                         number.";
                    };
                  ])
      in
      let sni_res =
        match
          Camavel.Config.Source.optional_nonempty src ~key:"TLS_SNI_MAP"
        with
        | None -> Ok []
        | Some raw -> parse_sni_map raw
      in
      match (timeout_res, sni_res) with
      | Ok handshake_timeout_s, Ok sni_certs ->
          Ok
            (Some
               {
                 default_cert = { cert_chain_path; private_key_path };
                 sni_certs;
                 alpn_protocols = [ "http/1.1" ];
                 handshake_timeout_s;
                 min_validity_days = 14;
               })
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e, _ | _, Error e -> Error e)
