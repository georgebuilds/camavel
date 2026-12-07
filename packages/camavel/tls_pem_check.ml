(* MIT License. Pure-OCaml, zero-TLS-dependency PEM & ASN.1 DER preflight
   validator for TLS_CERT_PATH / TLS_KEY_PATH in Camavel.Config_check. *)

type preflight_error = {
  code : string;
  key : string;
  message : string;
  remediation : string option;
}

type preflight_result =
  | Ok of { not_before : Ptime.t; not_after : Ptime.t }
  | Error of preflight_error

let err ~code ~key ~message ?remediation () =
  Error { code; key; message; remediation }

(* -------------------------------------------------------------------------- *)
(* Minimal strict PEM block extractor                                         *)
(* -------------------------------------------------------------------------- *)

type pem_block = { label : string; der : string }

let strip_whitespace s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | ' ' | '\t' | '\r' | '\n' -> ()
      | ch -> Buffer.add_char buf ch)
    s;
  Buffer.contents buf

let parse_pem_blocks raw : (pem_block list, string) result =
  let lines = String.split_on_char '\n' raw |> List.map String.trim in
  let begin_prefix = "-----BEGIN " in
  let end_prefix = "-----END " in
  let suffix = "-----" in
  let has_affix ~prefix ~suffix s =
    let plen = String.length prefix in
    let slen = String.length suffix in
    String.length s > plen + slen
    && String.starts_with ~prefix s
    && String.ends_with ~suffix s
  in
  let extract_label ~prefix ~suffix s =
    let plen = String.length prefix in
    let slen = String.length suffix in
    String.sub s plen (String.length s - plen - slen)
  in
  let rec loop acc current = function
    | [] -> (
        match current with
        | Some (lbl, _) ->
            Result.Error (Printf.sprintf "Unterminated PEM block %S" lbl)
        | None -> Result.Ok (List.rev acc))
    | line :: rest -> (
        match current with
        | None ->
            if has_affix ~prefix:begin_prefix ~suffix line then
              let lbl = extract_label ~prefix:begin_prefix ~suffix line in
              loop acc (Some (lbl, Buffer.create 256)) rest
            else loop acc None rest
        | Some (lbl, buf) ->
            if has_affix ~prefix:end_prefix ~suffix line then
              let end_lbl = extract_label ~prefix:end_prefix ~suffix line in
              if not (String.equal lbl end_lbl) then
                Result.Error
                  (Printf.sprintf "Mismatched PEM END label %S for BEGIN %S"
                     end_lbl lbl)
              else
                let b64 = strip_whitespace (Buffer.contents buf) in
                match Base64.decode b64 with
                | Result.Error (`Msg m) ->
                    Result.Error
                      (Printf.sprintf "Invalid Base64 inside PEM %S: %s" lbl m)
                | Result.Ok der -> loop ({ label = lbl; der } :: acc) None rest
            else (
              Buffer.add_string buf line;
              loop acc (Some (lbl, buf)) rest))
  in
  loop [] None lines

(* -------------------------------------------------------------------------- *)
(* Minimal strict ASN.1 DER parser                                            *)
(* -------------------------------------------------------------------------- *)

type der_node = { tag : int; content : string }

let parse_der_one (s : string) (pos : int) (limit : int) :
    (der_node * int, string) result =
  if pos >= limit then Result.Error "Unexpected end of DER input"
  else
    let tag = Char.code s.[pos] in
    if tag land 0x1f = 0x1f then
      Result.Error "Unsupported high-tag-number form in DER"
    else if pos + 1 >= limit then Result.Error "Truncated DER length"
    else
      let len_byte = Char.code s.[pos + 1] in
      if len_byte = 0x80 then Result.Error "Indefinite DER length is forbidden"
      else if len_byte < 0x80 then
        let len = len_byte in
        let start = pos + 2 in
        let next = start + len in
        if next > limit then Result.Error "DER value exceeds bounds"
        else Result.Ok ({ tag; content = String.sub s start len }, next)
      else
        let n_octets = len_byte land 0x7f in
        if n_octets = 0 || n_octets > 4 || pos + 2 + n_octets > limit then
          Result.Error "Invalid DER long-form length"
        else
          let len = ref 0 in
          for i = 0 to n_octets - 1 do
            len := (!len lsl 8) lor Char.code s.[pos + 2 + i]
          done;
          let start = pos + 2 + n_octets in
          let next = start + !len in
          if !len < 0 || next > limit then
            Result.Error "DER long-form value exceeds bounds"
          else Result.Ok ({ tag; content = String.sub s start !len }, next)

let parse_der_exact (s : string) : (der_node, string) result =
  let len = String.length s in
  match parse_der_one s 0 len with
  | Result.Error _ as e -> e
  | Result.Ok (node, next) ->
      if next <> len then Result.Error "Trailing bytes after DER element"
      else Result.Ok node

let parse_der_children (s : string) : (der_node list, string) result =
  let len = String.length s in
  let rec loop acc pos =
    if pos = len then Result.Ok (List.rev acc)
    else
      match parse_der_one s pos len with
      | Result.Error _ as e -> e
      | Result.Ok (node, next) -> loop (node :: acc) next
  in
  loop [] 0

let expect_tag expected (node : der_node) =
  if node.tag = expected then Result.Ok node
  else
    Result.Error
      (Printf.sprintf "Expected DER tag 0x%02x, got 0x%02x" expected node.tag)

let strip_leading_zero_byte s =
  let len = String.length s in
  let rec loop i =
    if i < len - 1 && s.[i] = '\x00' then loop (i + 1)
    else String.sub s i (len - i)
  in
  if len = 0 then s else loop 0

let decode_bit_string (node : der_node) : (string, string) result =
  match expect_tag 0x03 node with
  | Result.Error _ as e -> e
  | Result.Ok n ->
      if String.length n.content < 1 || Char.code n.content.[0] <> 0 then
        Result.Error "Invalid BIT STRING unused-bits prefix"
      else Result.Ok (String.sub n.content 1 (String.length n.content - 1))

(* Known DER OID encodings (content bytes without 0x06 tag/length) *)
let oid_rsa = "\x2a\x86\x48\x86\xf7\x0d\x01\x01\x01" (* 1.2.840.113549.1.1.1 *)
let oid_ec = "\x2a\x86\x48\xce\x3d\x02\x01" (* 1.2.840.10045.2.1 *)
let oid_ed25519 = "\x2b\x65\x70" (* 1.3.101.112 *)

let parse_digits s pos len =
  if pos + len > String.length s then None
  else
    let sub = String.sub s pos len in
    let ok = ref true in
    for i = 0 to len - 1 do
      match sub.[i] with '0' .. '9' -> () | _ -> ok := false
    done;
    if !ok then int_of_string_opt sub else None

let parse_x509_time (node : der_node) : (Ptime.t, string) result =
  let s = node.content in
  let build year month day hour min sec =
    match Ptime.of_date_time ((year, month, day), ((hour, min, sec), 0)) with
    | Some t -> Result.Ok t
    | None -> Result.Error ("Invalid calendar date/time in certificate: " ^ s)
  in
  if node.tag = 0x17 then
    (* UTCTime: YYMMDDHHMMSSZ *)
    if String.length s = 13 && s.[12] = 'Z' then
      match
        ( parse_digits s 0 2,
          parse_digits s 2 2,
          parse_digits s 4 2,
          parse_digits s 6 2,
          parse_digits s 8 2,
          parse_digits s 10 2 )
      with
      | Some yy, Some mo, Some d, Some h, Some mi, Some se ->
          let year = if yy >= 50 then 1900 + yy else 2000 + yy in
          build year mo d h mi se
      | _ -> Result.Error ("Malformed UTCTime: " ^ s)
    else Result.Error ("Unsupported UTCTime format: " ^ s)
  else if node.tag = 0x18 then
    (* GeneralizedTime: YYYYMMDDHHMMSSZ *)
    if String.length s = 15 && s.[14] = 'Z' then
      match
        ( parse_digits s 0 4,
          parse_digits s 4 2,
          parse_digits s 6 2,
          parse_digits s 8 2,
          parse_digits s 10 2,
          parse_digits s 12 2 )
      with
      | Some y, Some mo, Some d, Some h, Some mi, Some se ->
          build y mo d h mi se
      | _ -> Result.Error ("Malformed GeneralizedTime: " ^ s)
    else Result.Error ("Unsupported GeneralizedTime format: " ^ s)
  else Result.Error (Printf.sprintf "Unexpected ASN.1 Time tag 0x%02x" node.tag)

type pubkey_material =
  | Rsa of { n : string; e : string }
  | Ec of { curve_oid : string option; point : string }
  | Ed25519 of { pub : string }
  | Other of { oid : string; bits : string }

type cert_info = {
  not_before : Ptime.t;
  not_after : Ptime.t;
  pubkey : pubkey_material;
}

let parse_spki (spki_node : der_node) : (pubkey_material, string) result =
  match expect_tag 0x30 spki_node with
  | Result.Error _ as e -> e
  | Result.Ok _ -> (
      match parse_der_children spki_node.content with
      | Result.Ok [ alg_seq; pub_bits_node ] -> (
          match (expect_tag 0x30 alg_seq, decode_bit_string pub_bits_node) with
          | Result.Ok _, Result.Ok bits -> (
              match parse_der_children alg_seq.content with
              | Result.Ok (oid_node :: alg_rest) -> (
                  match expect_tag 0x06 oid_node with
                  | Result.Error _ as e -> e
                  | Result.Ok _ ->
                      let oid = oid_node.content in
                      if String.equal oid oid_rsa then
                        match parse_der_exact bits with
                        | Result.Ok rsa_seq -> (
                            match
                              ( expect_tag 0x30 rsa_seq,
                                parse_der_children rsa_seq.content )
                            with
                            | Result.Ok _, Result.Ok [ n_node; e_node ] -> (
                                match
                                  ( expect_tag 0x02 n_node,
                                    expect_tag 0x02 e_node )
                                with
                                | Result.Ok _, Result.Ok _ ->
                                    Result.Ok
                                      (Rsa
                                         {
                                           n =
                                             strip_leading_zero_byte
                                               n_node.content;
                                           e =
                                             strip_leading_zero_byte
                                               e_node.content;
                                         })
                                | _ ->
                                    Result.Error
                                      "Invalid RSA public key INTEGER fields")
                            | _ ->
                                Result.Error
                                  "Invalid RSA SubjectPublicKeyInfo sequence")
                        | Result.Error m -> Result.Error m
                      else if String.equal oid oid_ec then
                        let curve_oid =
                          match alg_rest with
                          | p :: _ when p.tag = 0x06 -> Some p.content
                          | _ -> None
                        in
                        Result.Ok (Ec { curve_oid; point = bits })
                      else if String.equal oid oid_ed25519 then
                        Result.Ok (Ed25519 { pub = bits })
                      else Result.Ok (Other { oid; bits }))
              | _ -> Result.Error "Invalid AlgorithmIdentifier in SPKI")
          | Result.Error m, _ | _, Result.Error m -> Result.Error m)
      | _ -> Result.Error "Invalid SubjectPublicKeyInfo DER structure")

let parse_leaf_certificate (der : string) : (cert_info, string) result =
  match parse_der_exact der with
  | Result.Error _ as e -> e
  | Result.Ok cert_seq -> (
      match (expect_tag 0x30 cert_seq, parse_der_children cert_seq.content) with
      | Result.Ok _, Result.Ok (tbs :: _sig_alg :: _sig_val :: _) -> (
          match (expect_tag 0x30 tbs, parse_der_children tbs.content) with
          | Result.Ok _, Result.Ok tbs_fields -> (
              (* Skip optional [0] EXPLICIT version tag (0xa0) *)
              let fields =
                match tbs_fields with
                | first :: rest when first.tag = 0xa0 -> rest
                | all -> all
              in
              match fields with
              | _serial :: _sig :: _issuer :: validity :: _subject :: spki :: _
                -> (
                  match
                    ( expect_tag 0x30 validity,
                      parse_der_children validity.content )
                  with
                  | Result.Ok _, Result.Ok [ nb_node; na_node ] -> (
                      match
                        ( parse_x509_time nb_node,
                          parse_x509_time na_node,
                          parse_spki spki )
                      with
                      | ( Result.Ok not_before,
                          Result.Ok not_after,
                          Result.Ok pubkey ) ->
                          Result.Ok { not_before; not_after; pubkey }
                      | Result.Error m, _, _
                      | _, Result.Error m, _
                      | _, _, Result.Error m ->
                          Result.Error m)
                  | _ -> Result.Error "Invalid X.509 Validity sequence")
              | _ -> Result.Error "X.509 TBSCertificate has too few fields")
          | Result.Error m, _ | _, Result.Error m -> Result.Error m)
      | _ -> Result.Error "Invalid X.509 Certificate top-level DER SEQUENCE")

type privkey_material =
  | Priv_rsa of { n : string; e : string }
  | Priv_ec of { curve_oid : string option; point : string option }
  | Priv_ed25519
  | Priv_other of { oid : string }

let parse_rsa_private_der (der : string) : (privkey_material, string) result =
  match parse_der_exact der with
  | Result.Error _ as e -> e
  | Result.Ok seq -> (
      match (expect_tag 0x30 seq, parse_der_children seq.content) with
      | Result.Ok _, Result.Ok (_ver :: n_node :: e_node :: _d :: _) -> (
          match (expect_tag 0x02 n_node, expect_tag 0x02 e_node) with
          | Result.Ok _, Result.Ok _ ->
              Result.Ok
                (Priv_rsa
                   {
                     n = strip_leading_zero_byte n_node.content;
                     e = strip_leading_zero_byte e_node.content;
                   })
          | _ -> Result.Error "Invalid RSAPrivateKey modulus/exponent INTEGERs")
      | _ -> Result.Error "Invalid PKCS#1 RSAPrivateKey DER sequence")

let parse_ec_private_der ?outer_curve_oid (der : string) :
    (privkey_material, string) result =
  match parse_der_exact der with
  | Result.Error _ as e -> e
  | Result.Ok seq -> (
      match (expect_tag 0x30 seq, parse_der_children seq.content) with
      | Result.Ok _, Result.Ok (_ver :: priv_oct :: rest) -> (
          match expect_tag 0x04 priv_oct with
          | Result.Error _ as e -> e
          | Result.Ok _ ->
              let curve_oid = ref outer_curve_oid in
              let point = ref None in
              List.iter
                (fun (node : der_node) ->
                  if node.tag = 0xa0 then
                    match parse_der_exact node.content with
                    | Result.Ok inner when inner.tag = 0x06 ->
                        curve_oid := Some inner.content
                    | _ -> ()
                  else if node.tag = 0xa1 then
                    match parse_der_exact node.content with
                    | Result.Ok inner -> (
                        match decode_bit_string inner with
                        | Result.Ok bits -> point := Some bits
                        | Result.Error _ -> ())
                    | Result.Error _ -> ())
                rest;
              Result.Ok (Priv_ec { curve_oid = !curve_oid; point = !point }))
      | _ -> Result.Error "Invalid SEC1 ECPrivateKey DER sequence")

let parse_pkcs8_private_der (der : string) : (privkey_material, string) result =
  match parse_der_exact der with
  | Result.Error _ as e -> e
  | Result.Ok seq -> (
      match (expect_tag 0x30 seq, parse_der_children seq.content) with
      | Result.Ok _, Result.Ok (_ver :: alg_seq :: key_oct :: _) -> (
          match (expect_tag 0x30 alg_seq, expect_tag 0x04 key_oct) with
          | Result.Ok _, Result.Ok _ -> (
              match parse_der_children alg_seq.content with
              | Result.Ok (oid_node :: alg_rest) -> (
                  match expect_tag 0x06 oid_node with
                  | Result.Error _ as e -> e
                  | Result.Ok _ ->
                      let oid = oid_node.content in
                      if String.equal oid oid_rsa then
                        parse_rsa_private_der key_oct.content
                      else if String.equal oid oid_ec then
                        let outer_curve_oid =
                          match alg_rest with
                          | p :: _ when p.tag = 0x06 -> Some p.content
                          | _ -> None
                        in
                        parse_ec_private_der ?outer_curve_oid key_oct.content
                      else if String.equal oid oid_ed25519 then
                        match parse_der_exact key_oct.content with
                        | Result.Ok seed
                          when seed.tag = 0x04
                               && String.length seed.content = 32 ->
                            Result.Ok Priv_ed25519
                        | _ ->
                            Result.Error
                              "Invalid Ed25519 PKCS#8 private key seed"
                      else Result.Ok (Priv_other { oid }))
              | _ -> Result.Error "Invalid PKCS#8 AlgorithmIdentifier")
          | Result.Error m, _ | _, Result.Error m -> Result.Error m)
      | _ -> Result.Error "Invalid PKCS#8 PrivateKeyInfo DER sequence")

let parse_private_key_block (block : pem_block) :
    (privkey_material, string) result =
  match block.label with
  | "PRIVATE KEY" -> parse_pkcs8_private_der block.der
  | "RSA PRIVATE KEY" -> parse_rsa_private_der block.der
  | "EC PRIVATE KEY" -> parse_ec_private_der block.der
  | other ->
      Result.Error
        (Printf.sprintf
           "Unsupported private key PEM label %S (expected PRIVATE KEY, RSA \
            PRIVATE KEY, or EC PRIVATE KEY)"
           other)

let keys_match (pub : pubkey_material) (priv : privkey_material) : bool =
  match (pub, priv) with
  | Rsa { n = n1; e = e1 }, Priv_rsa { n = n2; e = e2 } ->
      Eqaf.equal n1 n2 && Eqaf.equal e1 e2
  | ( Ec { curve_oid = c1; point = p1 },
      Priv_ec { curve_oid = c2; point = p2_opt } ) -> (
      let curve_ok =
        match (c1, c2) with Some a, Some b -> String.equal a b | _ -> true
      in
      if not curve_ok then false
      else match p2_opt with Some p2 -> Eqaf.equal p1 p2 | None -> true)
  | Ed25519 _, Priv_ed25519 -> true
  | Other { oid = o1; _ }, Priv_other { oid = o2 } -> String.equal o1 o2
  | _ -> false

let verify_pem_strings ~cert_pem ~key_pem ~min_days ~now =
  match parse_pem_blocks cert_pem with
  | Result.Error msg ->
      err ~code:"tls_pem_invalid" ~key:"TLS_CERT_PATH"
        ~message:(Printf.sprintf "Certificate PEM is invalid: %s." msg)
        ~remediation:
          "Provide a valid PEM-encoded X.509 certificate chain at \
           TLS_CERT_PATH."
        ()
  | Result.Ok cert_blocks -> (
      let cert_only =
        List.filter (fun b -> String.equal b.label "CERTIFICATE") cert_blocks
      in
      match cert_only with
      | [] ->
          err ~code:"tls_pem_invalid" ~key:"TLS_CERT_PATH"
            ~message:"No CERTIFICATE PEM block found in TLS_CERT_PATH."
            ~remediation:
              "Ensure TLS_CERT_PATH contains at least one -----BEGIN \
               CERTIFICATE----- block."
            ()
      | leaf :: _ -> (
          match parse_leaf_certificate leaf.der with
          | Result.Error msg ->
              err ~code:"tls_pem_invalid" ~key:"TLS_CERT_PATH"
                ~message:
                  (Printf.sprintf "Leaf X.509 certificate DER is invalid: %s."
                     msg)
                ~remediation:
                  "Replace TLS_CERT_PATH with a valid X.509 v3 PEM certificate."
                ()
          | Result.Ok cert -> (
              match parse_pem_blocks key_pem with
              | Result.Error msg ->
                  err ~code:"tls_pem_invalid" ~key:"TLS_KEY_PATH"
                    ~message:
                      (Printf.sprintf "Private key PEM is invalid: %s." msg)
                    ~remediation:
                      "Provide a valid unencrypted PEM private key at \
                       TLS_KEY_PATH."
                    ()
              | Result.Ok [] ->
                  err ~code:"tls_pem_invalid" ~key:"TLS_KEY_PATH"
                    ~message:"No PEM block found in TLS_KEY_PATH."
                    ~remediation:
                      "Ensure TLS_KEY_PATH contains a valid PEM private key."
                    ()
              | Result.Ok (key_block :: _) -> (
                  match parse_private_key_block key_block with
                  | Result.Error msg ->
                      err ~code:"tls_pem_invalid" ~key:"TLS_KEY_PATH"
                        ~message:
                          (Printf.sprintf "Private key DER is invalid: %s." msg)
                        ~remediation:
                          "Provide an unencrypted PKCS#8, PKCS#1 RSA, or SEC1 \
                           EC PEM private key."
                        ()
                  | Result.Ok priv ->
                      if not (keys_match cert.pubkey priv) then
                        err ~code:"tls_key_cert_mismatch" ~key:"TLS_KEY_PATH"
                          ~message:
                            "Private key at TLS_KEY_PATH does not match the \
                             leaf certificate public key at TLS_CERT_PATH."
                          ~remediation:
                            "Verify that TLS_CERT_PATH and TLS_KEY_PATH belong \
                             to the same certificate issuance."
                          ()
                      else if Ptime.compare cert.not_before now > 0 then
                        err ~code:"tls_cert_not_yet_valid" ~key:"TLS_CERT_PATH"
                          ~message:
                            (Printf.sprintf
                               "Leaf certificate is not yet valid (notBefore: \
                                %s)."
                               (Ptime.to_rfc3339 ~tz_offset_s:0 cert.not_before))
                          ~remediation:
                            "Install a certificate whose validity period has \
                             started and check host clock synchronization."
                          ()
                      else if Ptime.compare cert.not_after now <= 0 then
                        err ~code:"tls_cert_expired" ~key:"TLS_CERT_PATH"
                          ~message:
                            (Printf.sprintf
                               "Leaf certificate has expired (notAfter: %s)."
                               (Ptime.to_rfc3339 ~tz_offset_s:0 cert.not_after))
                          ~remediation:
                            "Renew the TLS certificate and reload the service."
                          ()
                      else
                        let remaining_s =
                          Ptime.Span.to_float_s (Ptime.diff cert.not_after now)
                        in
                        let min_s = float_of_int (max 0 min_days) *. 86400.0 in
                        if remaining_s < min_s then
                          let rem_days = remaining_s /. 86400.0 in
                          err ~code:"tls_cert_expiring_soon"
                            ~key:"TLS_CERT_PATH"
                            ~message:
                              (Printf.sprintf
                                 "Leaf certificate expires in %.1f days \
                                  (notAfter: %s), below the required %d-day \
                                  minimum."
                                 rem_days
                                 (Ptime.to_rfc3339 ~tz_offset_s:0 cert.not_after)
                                 min_days)
                            ~remediation:
                              (Printf.sprintf
                                 "Renew the certificate so at least %d days of \
                                  validity remain (or adjust --tls-min-days)."
                                 min_days)
                            ()
                        else
                          Ok
                            {
                              not_before = cert.not_before;
                              not_after = cert.not_after;
                            }))))

let read_file_strict ~key ~code path =
  if not (Sys.file_exists path) then
    Result.Error
      {
        code;
        key;
        message = Printf.sprintf "TLS file does not exist: %s." path;
        remediation =
          Some
            (Printf.sprintf "Ensure %s points to a readable PEM file on disk."
               key);
      }
  else
    try Result.Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error msg ->
      Result.Error
        {
          code;
          key;
          message = Printf.sprintf "Unable to read %s (%s): %s." key path msg;
          remediation =
            Some
              (Printf.sprintf
                 "Check file permissions on %s so the runtime user can read it."
                 path);
        }

let verify ~cert_path ~key_path ~min_days ~now =
  match
    read_file_strict ~key:"TLS_CERT_PATH" ~code:"tls_cert_missing" cert_path
  with
  | Result.Error e -> Error e
  | Result.Ok cert_pem -> (
      match
        read_file_strict ~key:"TLS_KEY_PATH" ~code:"tls_key_missing" key_path
      with
      | Result.Error e -> Error e
      | Result.Ok key_pem ->
          verify_pem_strings ~cert_pem ~key_pem ~min_days ~now)
