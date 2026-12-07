(* MIT License. Authoritative X509 preflight verifier for Camavel.Config_check. *)

let fail ~code ~key ~message ~remediation :
    Camavel.Config_check.tls_preflight_result =
  Camavel.Tls_pem_check.Error
    { code; key; message; remediation = Some remediation }

let read_file ~key ~code path =
  if not (Sys.file_exists path) then
    Error
      (fail ~code ~key
         ~message:(Printf.sprintf "TLS file does not exist: %s." path)
         ~remediation:
           (Printf.sprintf "Ensure %s points to a readable PEM file on disk."
              key))
  else
    try Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error msg ->
      Error
        (fail ~code ~key
           ~message:(Printf.sprintf "Unable to read %s (%s): %s." key path msg)
           ~remediation:(Printf.sprintf "Verify read permissions on %s." path))

let verify ~cert_path ~key_path ~min_days ~now :
    Camavel.Config_check.tls_preflight_result =
  match read_file ~key:"TLS_CERT_PATH" ~code:"tls_cert_missing" cert_path with
  | Error res -> res
  | Ok cert_pem -> (
      match read_file ~key:"TLS_KEY_PATH" ~code:"tls_key_missing" key_path with
      | Error res -> res
      | Ok key_pem -> (
          match X509.Certificate.decode_pem_multiple cert_pem with
          | Error (`Msg msg) ->
              fail ~code:"tls_pem_invalid" ~key:"TLS_CERT_PATH"
                ~message:(Printf.sprintf "Certificate PEM is invalid: %s." msg)
                ~remediation:
                  "Provide a valid PEM-encoded X.509 certificate chain at \
                   TLS_CERT_PATH."
          | Ok [] ->
              fail ~code:"tls_pem_invalid" ~key:"TLS_CERT_PATH"
                ~message:"Certificate chain at TLS_CERT_PATH is empty."
                ~remediation:
                  "Provide a non-empty X.509 certificate chain at \
                   TLS_CERT_PATH."
          | Ok (leaf :: _) -> (
              match X509.Private_key.decode_pem key_pem with
              | Error (`Msg msg) ->
                  fail ~code:"tls_pem_invalid" ~key:"TLS_KEY_PATH"
                    ~message:
                      (Printf.sprintf "Private key PEM is invalid: %s." msg)
                    ~remediation:
                      "Provide a valid unencrypted PEM private key at \
                       TLS_KEY_PATH."
              | Ok priv ->
                  let cert_fp =
                    X509.Public_key.fingerprint ~hash:`SHA256
                      (X509.Certificate.public_key leaf)
                  in
                  let key_fp =
                    X509.Public_key.fingerprint ~hash:`SHA256
                      (X509.Private_key.public priv)
                  in
                  if not (Eqaf.equal cert_fp key_fp) then
                    fail ~code:"tls_key_cert_mismatch" ~key:"TLS_KEY_PATH"
                      ~message:
                        "Private key at TLS_KEY_PATH does not match the leaf \
                         certificate public key at TLS_CERT_PATH."
                      ~remediation:
                        "Verify that TLS_CERT_PATH and TLS_KEY_PATH belong to \
                         the same certificate issuance."
                  else
                    let not_before, not_after =
                      X509.Certificate.validity leaf
                    in
                    if Ptime.compare not_before now > 0 then
                      fail ~code:"tls_cert_not_yet_valid" ~key:"TLS_CERT_PATH"
                        ~message:
                          (Printf.sprintf
                             "Leaf certificate is not yet valid (notBefore: \
                              %s)."
                             (Ptime.to_rfc3339 ~tz_offset_s:0 not_before))
                        ~remediation:
                          "Install a certificate whose validity window has \
                           started."
                    else if Ptime.compare not_after now <= 0 then
                      fail ~code:"tls_cert_expired" ~key:"TLS_CERT_PATH"
                        ~message:
                          (Printf.sprintf
                             "Leaf certificate has expired (notAfter: %s)."
                             (Ptime.to_rfc3339 ~tz_offset_s:0 not_after))
                        ~remediation:
                          "Renew the certificate and reload the service."
                    else
                      let remaining_s =
                        Ptime.Span.to_float_s (Ptime.diff not_after now)
                      in
                      let min_s = float_of_int (max 0 min_days) *. 86400.0 in
                      if remaining_s < min_s then
                        fail ~code:"tls_cert_expiring_soon" ~key:"TLS_CERT_PATH"
                          ~message:
                            (Printf.sprintf
                               "Leaf certificate expires in %.1f days \
                                (notAfter: %s), below the required %d-day \
                                minimum."
                               (remaining_s /. 86400.0)
                               (Ptime.to_rfc3339 ~tz_offset_s:0 not_after)
                               min_days)
                          ~remediation:
                            (Printf.sprintf
                               "Renew the certificate so at least %d days of \
                                validity remain."
                               min_days)
                      else Camavel.Tls_pem_check.Ok { not_before; not_after })))
