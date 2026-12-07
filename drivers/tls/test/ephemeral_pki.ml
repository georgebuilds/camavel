(* MIT License. Offline ephemeral X.509 PKI generator using pure-OCaml X509. *)

type ca = { cert : X509.Certificate.t; key : X509.Private_key.t }

type issued = {
  cert : X509.Certificate.t;
  chain : X509.Certificate.t list;
  key : X509.Private_key.t;
  cert_pem : string;
  key_pem : string;
  fingerprint_hex : string;
}

let rng_started = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_started false true then
    Mirage_crypto_rng_unix.use_default ()

let shift_time t offset_s =
  let abs_s = Float.abs offset_s in
  let span = Option.get (Ptime.Span.of_float_s abs_s) in
  if offset_s >= 0.0 then Option.get (Ptime.add_span t span)
  else Option.get (Ptime.sub_span t span)

let hex_of_raw s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let dn_cn name =
  [
    X509.Distinguished_name.(
      Relative_distinguished_name.singleton (CN (Common_name.v name)));
  ]

let create_ca ?(now = Ptime_clock.now ())
    ?(common_name = "Camavel Ephemeral CA") () =
  ensure_rng ();
  let key = X509.Private_key.generate `P256 in
  let subject = dn_cn common_name in
  let csr =
    match X509.Signing_request.create subject key with
    | Ok c -> c
    | Error (`Msg m) -> failwith ("create_ca CSR failed: " ^ m)
  in
  let valid_from = shift_time now (-3600.0) in
  let valid_until = shift_time now (365.0 *. 86400.0) in
  let extensions =
    X509.Extension.(
      empty
      |> add Basic_constraints (true, (true, None))
      |> add Key_usage (true, [ `Key_cert_sign; `CRL_sign; `Digital_signature ]))
  in
  let cert =
    match
      X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions key
        subject
    with
    | Ok c -> c
    | Error err ->
        failwith
          (Format.asprintf "create_ca sign failed: %a"
             X509.Validation.pp_signature_error err)
  in
  { cert; key }

let issue_server_cert ?(now = Ptime_clock.now ())
    ?(valid_from_offset_s = -3600.0) ?(valid_until_offset_s = 90.0 *. 86400.0)
    ?(key_type = `P256) ~(ca : ca) ~hosts () =
  ensure_rng ();
  let primary = match hosts with h :: _ -> h | [] -> "localhost" in
  let key = X509.Private_key.generate key_type in
  let subject = dn_cn primary in
  let csr =
    match X509.Signing_request.create subject key with
    | Ok c -> c
    | Error (`Msg m) -> failwith ("issue_server_cert CSR failed: " ^ m)
  in
  let valid_from = shift_time now valid_from_offset_s in
  let valid_until = shift_time now valid_until_offset_s in
  let san = X509.General_name.(singleton DNS hosts) in
  let extensions =
    X509.Extension.(
      empty
      |> add Basic_constraints (true, (false, None))
      |> add Key_usage (true, [ `Digital_signature; `Key_encipherment ])
      |> add Ext_key_usage (false, [ `Server_auth ])
      |> add Subject_alt_name (false, san))
  in
  let cert =
    match
      X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions ca.key
        (X509.Certificate.subject ca.cert)
    with
    | Ok c -> c
    | Error err ->
        failwith
          (Format.asprintf "issue_server_cert sign failed: %a"
             X509.Validation.pp_signature_error err)
  in
  let chain = [ cert; ca.cert ] in
  let cert_pem = X509.Certificate.encode_pem_multiple chain in
  let key_pem = X509.Private_key.encode_pem key in
  let fingerprint_hex =
    hex_of_raw (X509.Certificate.fingerprint `SHA256 cert)
  in
  { cert; chain; key; cert_pem; key_pem; fingerprint_hex }

let write_file_atomic ~path content =
  let tmp =
    Printf.sprintf "%s.tmp.%d.%06x" path (Unix.getpid ())
      (Random.bits () land 0xFFFFFF)
  in
  Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc content);
  Unix.rename tmp path

let write_issued_atomic ~dir ~cert_name ~key_name issued =
  let cert_path = Filename.concat dir cert_name in
  let key_path = Filename.concat dir key_name in
  write_file_atomic ~path:cert_path issued.cert_pem;
  write_file_atomic ~path:key_path issued.key_pem;
  (cert_path, key_path)
