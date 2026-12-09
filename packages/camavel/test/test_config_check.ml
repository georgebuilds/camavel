(* MIT License. Unit and QCheck2 property tests for Camavel.Config_check. *)

let contains_sub ~sub s =
  let sl = String.length sub in
  let hl = String.length s in
  if sl = 0 then true
  else if sl > hl then false
  else
    let rec loop i =
      if i + sl > hl then false
      else if String.sub s i sl = sub then true
      else loop (i + 1)
    in
    loop 0

let hex_of_bytes s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let high_entropy_app_key =
  let raw = String.init 32 (fun i -> Char.chr (((i * 73) + 19) land 0xff)) in
  "base64:" ^ Base64.encode_string ~pad:true raw

let with_temp_vite_public_dir ?(omit_asset = false) ?(empty_asset = false)
    ?(omit_manifest = false) fn =
  let base =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cfg_check_%d_%d" (Unix.getpid ())
         (Random.bits ()))
  in
  let rec mkdir_p p =
    if p = "" || p = "." || p = "/" || Sys.file_exists p then ()
    else (
      mkdir_p (Filename.dirname p);
      try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  let rec rm_rf p =
    if Sys.file_exists p then
      if Sys.is_directory p then (
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        Unix.rmdir p)
      else Unix.unlink p
  in
  let write_file p contents =
    mkdir_p (Filename.dirname p);
    let oc = open_out_bin p in
    Fun.protect
      ~finally:(fun () -> close_out_noerr oc)
      (fun () -> output_string oc contents)
  in
  Fun.protect
    ~finally:(fun () -> try rm_rf base with _ -> ())
    (fun () ->
      mkdir_p base;
      if not omit_manifest then
        write_file
          (Filename.concat base "build/.vite/manifest.json")
          {|{"resources/js/app.ts":{"file":"assets/app-abc123.js","css":["assets/app-abc123.css"],"isEntry":true}}|};
      if not omit_asset then (
        write_file
          (Filename.concat base "build/assets/app-abc123.js")
          (if empty_asset then "" else "console.log('camavel');\n");
        write_file
          (Filename.concat base "build/assets/app-abc123.css")
          "body { margin: 0; }\n");
      fn base)

let disk_file_exists p = Sys.file_exists p && not (Sys.is_directory p)

let disk_file_size p =
  try Some (Int64.of_int (Unix.stat p).Unix.st_size)
  with Unix.Unix_error _ -> None

let find_check (r : Camavel.Config_check.report) id =
  match
    List.find_opt
      (fun (c : Camavel.Config_check.check_item) -> c.id = id)
      r.checks
  with
  | Some c -> c
  | None -> Alcotest.fail ("Missing check item: " ^ id)

let base_valid_env ~public_dir =
  [
    ("APP_ENV", "production");
    ("APP_NAME", "CamavelProd");
    ("APP_URL", "https://publish.example.com");
    ("APP_KEY", high_entropy_app_key);
    ( "DATABASE_URL",
      "postgresql://camavel:SuperSecretDbPass99@postgres:5432/camavel" );
    ("PUBLIC_DIR", public_dir);
    ("TRUSTED_PROXIES", "172.28.0.0/24");
    ("SESSION_DRIVER", "database");
    ("MAIL_DRIVER", "smtp");
    ("SECURE_COOKIES", "true");
  ]

let override_env base extra =
  List.fold_left
    (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc)
    base extra

let test_valid_production_and_secret_redaction () =
  with_temp_vite_public_dir @@ fun public_dir ->
  let env_pairs = base_valid_env ~public_dir in
  let source = Camavel.Config.Source.of_assoc env_pairs in
  let report =
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~source ~file_exists:disk_file_exists ~file_size:disk_file_size ()
  in
  Alcotest.(check bool) "valid prod report ok=true" true report.ok;
  Alcotest.(check int) "7 checks emitted" 7 (List.length report.checks);
  Alcotest.(check bool)
    "fingerprint present" true
    (Option.is_some report.fingerprint);
  List.iter
    (fun (c : Camavel.Config_check.check_item) ->
      Alcotest.(check bool)
        (c.id ^ " passed") true
        (c.status = Camavel.Config_check.Pass))
    report.checks;
  let json = Camavel.Config_check.report_to_yojson report in
  let rendered = Yojson.Safe.to_string json in
  Alcotest.(check bool)
    "does not leak APP_KEY" false
    (contains_sub ~sub:high_entropy_app_key rendered);
  Alcotest.(check bool)
    "does not leak DB password" false
    (contains_sub ~sub:"SuperSecretDbPass99" rendered);
  Alcotest.(check bool)
    "contains redacted marker" true
    (contains_sub ~sub:"<REDACTED>" rendered)

let test_failure_matrix_all_six_checks () =
  with_temp_vite_public_dir @@ fun public_dir ->
  let base = base_valid_env ~public_dir in
  let eval_with ?allow_local_https ?allow_direct_http_edge ?allow_chaos_probes
      ?(pub = public_dir) extra =
    let pairs = override_env base extra in
    let source = Camavel.Config.Source.of_assoc pairs in
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~public_dir_override:pub ?allow_local_https ?allow_direct_http_edge
      ?allow_chaos_probes ~source ~file_exists:disk_file_exists
      ~file_size:disk_file_size ()
  in

  (* 1. APP_KEY failures *)
  let r_missing =
    let pairs = List.remove_assoc "APP_KEY" base in
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~source:(Camavel.Config.Source.of_assoc pairs)
      ~file_exists:disk_file_exists ~file_size:disk_file_size ()
  in
  Alcotest.(check bool) "missing APP_KEY fails" false r_missing.ok;
  Alcotest.(check string)
    "app_key_missing" "app_key_missing"
    (find_check r_missing "app_key_entropy").code;

  let secret_short = "MyShortSecretValue123" in
  let r_short = eval_with [ ("APP_KEY", secret_short) ] in
  Alcotest.(check string)
    "app_key_decode_failed" "app_key_decode_failed"
    (find_check r_short "app_key_entropy").code;
  Alcotest.(check bool)
    "short secret not echoed" false
    (contains_sub ~sub:secret_short
       (Yojson.Safe.to_string (Camavel.Config_check.report_to_yojson r_short)));

  let placeholder_key = "0123456789abcdef0123456789abcdef" in
  let r_placeholder = eval_with [ ("APP_KEY", placeholder_key) ] in
  Alcotest.(check string)
    "known placeholder rejected" "app_key_low_entropy"
    (find_check r_placeholder "app_key_entropy").code;
  Alcotest.(check bool)
    "placeholder secret not echoed" false
    (contains_sub ~sub:placeholder_key
       (Yojson.Safe.to_string
          (Camavel.Config_check.report_to_yojson r_placeholder)));

  let low_ent_key = String.make 48 'A' in
  let r_low = eval_with [ ("APP_KEY", low_ent_key) ] in
  Alcotest.(check string)
    "all-A rejected" "app_key_low_entropy"
    (find_check r_low "app_key_entropy").code;

  (* 2. APP_URL & SECURE_COOKIES failures *)
  let r_http = eval_with [ ("APP_URL", "http://publish.example.com") ] in
  Alcotest.(check string)
    "http rejected" "app_url_not_https" (find_check r_http "app_url_https").code;

  let r_loop = eval_with [ ("APP_URL", "https://localhost") ] in
  Alcotest.(check string)
    "loopback rejected by default" "app_url_loopback_forbidden"
    (find_check r_loop "app_url_https").code;

  let r_loop_ok =
    eval_with ~allow_local_https:true [ ("APP_URL", "https://localhost") ]
  in
  Alcotest.(check bool) "loopback allowed with opt-in" true r_loop_ok.ok;

  let r_insec = eval_with [ ("SECURE_COOKIES", "false") ] in
  Alcotest.(check string)
    "insecure cookies rejected" "insecure_cookies_in_production"
    (find_check r_insec "app_url_https").code;

  (* 3. DATABASE_URL failures and SQLite opt-in warning *)
  let r_sqlite = eval_with [ ("DATABASE_URL", "sqlite3:///srv/app.sqlite3") ] in
  Alcotest.(check bool) "sqlite fails in prod" false r_sqlite.ok;
  Alcotest.(check string)
    "sqlite_forbidden_in_production" "sqlite_forbidden_in_production"
    (find_check r_sqlite "database_url_postgres").code;

  let r_sqlite_opt =
    eval_with
      [
        ("DATABASE_URL", "sqlite3:///srv/app.sqlite3");
        ("CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION", "true");
      ]
  in
  Alcotest.(check bool) "sqlite opt-in passes with warn" true r_sqlite_opt.ok;
  Alcotest.(check bool)
    "sqlite opt-in status Warn" true
    ((find_check r_sqlite_opt "database_url_postgres").status
   = Camavel.Config_check.Warn);

  let r_bad_db =
    eval_with [ ("DATABASE_URL", "mysql://u:MyHiddenDbPw@host/db") ]
  in
  Alcotest.(check string)
    "invalid_database_url" "invalid_database_url"
    (find_check r_bad_db "database_url_postgres").code;
  Alcotest.(check bool)
    "invalid DB password not echoed" false
    (contains_sub ~sub:"MyHiddenDbPw"
       (Yojson.Safe.to_string (Camavel.Config_check.report_to_yojson r_bad_db)));

  (* 4. Vite manifest & asset failures *)
  let r_dev_vite =
    eval_with [ ("CAMAVEL_VITE_ORIGIN", "http://127.0.0.1:5173") ]
  in
  Alcotest.(check string)
    "dev_vite_origin_in_production" "dev_vite_origin_in_production"
    (find_check r_dev_vite "vite_manifest_present").code;

  with_temp_vite_public_dir ~omit_manifest:true (fun no_manifest_dir ->
      let r = eval_with ~pub:no_manifest_dir [] in
      Alcotest.(check string)
        "vite_manifest_missing" "vite_manifest_missing"
        (find_check r "vite_manifest_present").code);

  with_temp_vite_public_dir ~omit_asset:true (fun no_asset_dir ->
      let r = eval_with ~pub:no_asset_dir [] in
      Alcotest.(check string)
        "vite_asset_missing" "vite_asset_missing"
        (find_check r "vite_manifest_present").code);

  with_temp_vite_public_dir ~empty_asset:true (fun empty_asset_dir ->
      let r = eval_with ~pub:empty_asset_dir [] in
      Alcotest.(check string)
        "empty asset rejected" "vite_asset_missing"
        (find_check r "vite_manifest_present").code);

  (* 5. TRUSTED_PROXIES failures *)
  let r_empty_tp = eval_with [ ("TRUSTED_PROXIES", "") ] in
  Alcotest.(check string)
    "empty_trusted_proxies_in_production" "empty_trusted_proxies_in_production"
    (find_check r_empty_tp "trusted_proxies_cidr").code;

  let r_direct_ok =
    eval_with ~allow_direct_http_edge:true [ ("TRUSTED_PROXIES", "") ]
  in
  Alcotest.(check bool)
    "direct http edge allows empty proxies" true r_direct_ok.ok;

  List.iter
    (fun bad_cidr ->
      let r = eval_with [ ("TRUSTED_PROXIES", bad_cidr) ] in
      Alcotest.(check string)
        ("wildcard rejected: " ^ bad_cidr)
        "wildcard_trusted_proxy_forbidden"
        (find_check r "trusted_proxies_cidr").code)
    [ "0.0.0.0/0"; "::/0"; "10.0.0.0/7"; "2001:db8::/15" ];

  let r_bad_tp = eval_with [ ("TRUSTED_PROXIES", "not-a-cidr") ] in
  Alcotest.(check string)
    "invalid_trusted_proxy_cidr" "invalid_trusted_proxy_cidr"
    (find_check r_bad_tp "trusted_proxies_cidr").code;

  (* 6. Production drivers and chaos probes *)
  let r_mem_sess = eval_with [ ("SESSION_DRIVER", "memory") ] in
  Alcotest.(check string)
    "ephemeral_session_driver_in_production"
    "ephemeral_session_driver_in_production"
    (find_check r_mem_sess "production_drivers_and_probes").code;

  let r_mail_cap = eval_with [ ("MAIL_DRIVER", "capture") ] in
  Alcotest.(check string)
    "mail_capture_in_production" "mail_capture_in_production"
    (find_check r_mail_cap "production_drivers_and_probes").code;

  let r_chaos = eval_with [ ("CAMAVEL_ENABLE_CHAOS_PROBES", "true") ] in
  Alcotest.(check string)
    "chaos_probes_enabled_in_production" "chaos_probes_enabled_in_production"
    (find_check r_chaos "production_drivers_and_probes").code;

  let r_chaos_ok =
    eval_with ~allow_chaos_probes:true
      [ ("CAMAVEL_ENABLE_CHAOS_PROBES", "true") ]
  in
  Alcotest.(check bool)
    "chaos probes allowed with explicit flag" true r_chaos_ok.ok

let test_qcheck_entropy_and_cidr_500 () =
  (* 250 low-entropy / high-entropy key cases *)
  let gen_key_case =
    QCheck2.Gen.(
      oneof
        [
          map
            (fun (b1, b2) ->
              let s =
                String.init 32 (fun i ->
                    Char.chr (if i mod 2 = 0 then b1 else b2))
              in
              (`Low, "hex:" ^ hex_of_bytes s))
            (pair (int_range 0 255) (int_range 0 255));
          map
            (fun seed ->
              (* Construct 32 distinct pseudorandom bytes (entropy = 5.0 bits/byte) *)
              let s =
                String.init 32 (fun i ->
                    Char.chr (((seed * 31) + (i * 7)) land 0xff))
              in
              (`High, "base64:" ^ Base64.encode_string ~pad:true s))
            (int_range 0 10000);
        ])
  in
  let prop_entropy =
    QCheck2.Test.make ~count:250 ~name:"APP_KEY entropy classification"
      gen_key_case (fun (kind, raw) ->
        let item =
          Camavel.Config_check.check_app_key_entropy ~raw_app_key:(Some raw)
        in
        let no_leak =
          (not (contains_sub ~sub:raw item.message))
          &&
          match item.remediation with
          | None -> true
          | Some r -> not (contains_sub ~sub:raw r)
        in
        let status_ok =
          match kind with
          | `Low ->
              item.status = Camavel.Config_check.Fail
              && String.equal item.code "app_key_low_entropy"
          | `High ->
              item.status = Camavel.Config_check.Pass
              && String.equal item.code "app_key_valid"
        in
        no_leak && status_ok)
  in
  QCheck2.Test.check_exn prop_entropy;

  (* 250 IPv4/IPv6 CIDR bound cases *)
  let gen_cidr_case =
    QCheck2.Gen.(
      oneof
        [
          map
            (fun (a, b, bits) ->
              let cidr = Printf.sprintf "%d.%d.0.0/%d" a b bits in
              (bits >= 8, cidr))
            (triple (int_range 10 223) (int_range 0 255) (int_range 0 32));
          map
            (fun (seg, bits) ->
              let cidr = Printf.sprintf "fd%02x::/%d" seg bits in
              (bits >= 16, cidr))
            (pair (int_range 0 255) (int_range 0 128));
        ])
  in
  with_temp_vite_public_dir @@ fun public_dir ->
  let base = base_valid_env ~public_dir in
  let prop_cidr =
    QCheck2.Test.make ~count:250 ~name:"TRUSTED_PROXIES CIDR bounds"
      gen_cidr_case (fun (expect_pass, cidr) ->
        let pairs = override_env base [ ("TRUSTED_PROXIES", cidr) ] in
        let source = Camavel.Config.Source.of_assoc pairs in
        let report =
          Camavel.Config_check.evaluate
            ~target_env:Camavel.Config.App_env.Production ~source
            ~file_exists:disk_file_exists ~file_size:disk_file_size ()
        in
        let item = find_check report "trusted_proxies_cidr" in
        if expect_pass then
          item.status = Camavel.Config_check.Pass
          && String.equal item.code "trusted_proxies_ok"
        else
          item.status = Camavel.Config_check.Fail
          && String.equal item.code "wildcard_trusted_proxy_forbidden")
  in
  QCheck2.Test.check_exn prop_cidr

let test_inertia_ssr_and_history_config () =
  with_temp_vite_public_dir @@ fun public_dir ->
  let base = base_valid_env ~public_dir in
  let ok_pairs =
    override_env base
      [
        ("CAMAVEL_INERTIA_ENCRYPT_HISTORY", "true");
        ("CAMAVEL_INERTIA_SSR_URL", "http://127.0.0.1:13714/render");
        ("CAMAVEL_INERTIA_SSR_TIMEOUT_MS", "250");
      ]
  in
  let ok_src = Camavel.Config.Source.of_assoc ok_pairs in
  (match Camavel.Config.decode ok_src with
  | Ok cfg ->
      Alcotest.(check bool)
        "inertia_encrypt_history=true" true cfg.inertia_encrypt_history;
      Alcotest.(check (option string))
        "inertia_ssr_url parsed" (Some "http://127.0.0.1:13714/render")
        cfg.inertia_ssr_url;
      Alcotest.(check int)
        "inertia_ssr_timeout_ms=250" 250 cfg.inertia_ssr_timeout_ms
  | Error issues ->
      Alcotest.fail
        ("Expected valid Inertia config: "
        ^ Camavel.Config.Boot_error.to_human_string issues));
  let bad_pairs =
    override_env base
      [ ("CAMAVEL_INERTIA_SSR_URL", "http://remote.example.com:13714/render") ]
  in
  let bad_src = Camavel.Config.Source.of_assoc bad_pairs in
  let report =
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~source:bad_src ~file_exists:disk_file_exists ~file_size:disk_file_size ()
  in
  Alcotest.(check bool) "remote SSR URL fails config:check" false report.ok;
  let item = find_check report "production_drivers_and_probes" in
  Alcotest.(check string)
    "remote SSR URL failure code" "invalid_inertia_ssr_url" item.code

(* Minimal ASN.1 DER encoder strictly for deterministic offline X.509 test fixtures *)
let der_len n =
  if n < 0x80 then String.make 1 (Char.chr n)
  else if n < 0x100 then Printf.sprintf "\x81%c" (Char.chr n)
  else Printf.sprintf "\x82%c%c" (Char.chr (n lsr 8)) (Char.chr (n land 0xff))

let der_tlv tag content =
  String.make 1 (Char.chr tag) ^ der_len (String.length content) ^ content

let der_seq items = der_tlv 0x30 (String.concat "" items)

let der_int bytes =
  let padded =
    if String.length bytes > 0 && Char.code bytes.[0] >= 0x80 then
      "\x00" ^ bytes
    else bytes
  in
  der_tlv 0x02 padded

let der_oid bytes = der_tlv 0x06 bytes
let der_null = "\x05\x00"
let der_bit_string bytes = der_tlv 0x03 ("\x00" ^ bytes)
let der_utc_time s = der_tlv 0x17 s
let der_gen_time s = der_tlv 0x18 s

let pem_wrap label der =
  Printf.sprintf "-----BEGIN %s-----\n%s\n-----END %s-----\n" label
    (Base64.encode_string ~pad:true der)
    label

let make_rsa_fixture ~modulus ~exponent ~not_before_der ~not_after_der =
  let rsa_oid = "\x2a\x86\x48\x86\xf7\x0d\x01\x01\x01" in
  let alg_id = der_seq [ der_oid rsa_oid; der_null ] in
  let spki =
    der_seq
      [ alg_id; der_bit_string (der_seq [ der_int modulus; der_int exponent ]) ]
  in
  let validity = der_seq [ not_before_der; not_after_der ] in
  let tbs =
    der_seq
      [
        der_tlv 0xa0 (der_int "\x02");
        der_int "\x01";
        alg_id;
        der_seq [];
        validity;
        der_seq [];
        spki;
      ]
  in
  let cert_der = der_seq [ tbs; alg_id; der_bit_string "\x00" ] in
  let pkcs1_der =
    der_seq
      [
        der_int "\x00";
        der_int modulus;
        der_int exponent;
        der_int "\x01";
        der_int "\x02";
        der_int "\x03";
        der_int "\x04";
        der_int "\x05";
        der_int "\x06";
      ]
  in
  let pkcs8_der = der_seq [ der_int "\x00"; alg_id; der_tlv 0x04 pkcs1_der ] in
  ( pem_wrap "CERTIFICATE" cert_der,
    pem_wrap "PRIVATE KEY" pkcs8_der,
    pem_wrap "RSA PRIVATE KEY" pkcs1_der )

let test_production_driver_guards () =
  with_temp_vite_public_dir @@ fun public_dir ->
  let base = base_valid_env ~public_dir in
  let evaluate overrides =
    let source = Camavel.Config.Source.of_assoc (override_env base overrides) in
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~source ~file_exists:disk_file_exists ~file_size:disk_file_size ()
  in
  let check_code overrides expected =
    let r = evaluate overrides in
    Alcotest.(check bool) ("production driver " ^ expected) false r.ok;
    Alcotest.(check string)
      ("production driver code " ^ expected)
      expected (find_check r "production_drivers_and_probes").code
  in
  check_code
    [ ("SESSION_DRIVER", "memory") ]
    "ephemeral_session_driver_in_production";
  check_code [ ("MAIL_DRIVER", "http") ] "mail_http_credentials_missing";
  check_code
    [
      ("STORAGE_DRIVER", "s3");
      ("S3_BUCKET", "");
      ("AWS_ACCESS_KEY_ID", "");
      ("AWS_SECRET_ACCESS_KEY", "");
    ]
    "s3_credentials_missing";
  check_code
    [ ("CAMAVEL_INERTIA_SSR_URL", "http://remote.example.com/render") ]
    "invalid_inertia_ssr_url";
  let allowed_capture =
    evaluate
      [
        ("MAIL_DRIVER", "capture");
        ("CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION", "true");
      ]
  in
  let item = find_check allowed_capture "production_drivers_and_probes" in
  Alcotest.(check bool)
    "acknowledged capture mail is a warning" true
    (item.status = Camavel.Config_check.Warn);
  Alcotest.(check string)
    "acknowledged capture mail code" "mail_capture_allowed_in_production"
    item.code;
  let good_ssr =
    evaluate [ ("CAMAVEL_INERTIA_SSR_URL", "http://127.0.0.1:13714/render") ]
  in
  Alcotest.(check bool) "loopback SSR passes" true good_ssr.ok

let test_tls_certificate_preflight_matrix () =
  let now = Option.get (Ptime.of_date_time ((2026, 6, 1), ((12, 0, 0), 0))) in
  let mod_a = String.make 32 '\xab' in
  let mod_b = String.make 32 '\xcd' in
  let exp = "\x01\x00\x01" in
  let valid_cert, valid_key_p8, valid_key_p1 =
    make_rsa_fixture ~modulus:mod_a ~exponent:exp
      ~not_before_der:(der_utc_time "260101000000Z")
      ~not_after_der:(der_utc_time "261231235959Z")
  in
  let _other_cert, mismatched_key, _ =
    make_rsa_fixture ~modulus:mod_b ~exponent:exp
      ~not_before_der:(der_utc_time "260101000000Z")
      ~not_after_der:(der_utc_time "261231235959Z")
  in
  let expired_cert, expired_key, _ =
    make_rsa_fixture ~modulus:mod_a ~exponent:exp
      ~not_before_der:(der_utc_time "250101000000Z")
      ~not_after_der:(der_utc_time "260501000000Z")
  in
  let soon_cert, soon_key, _ =
    make_rsa_fixture ~modulus:mod_a ~exponent:exp
      ~not_before_der:(der_utc_time "260101000000Z")
      ~not_after_der:(der_gen_time "20260606120000Z")
  in
  let future_cert, future_key, _ =
    make_rsa_fixture ~modulus:mod_a ~exponent:exp
      ~not_before_der:(der_utc_time "260701000000Z")
      ~not_after_der:(der_utc_time "261231235959Z")
  in
  with_temp_vite_public_dir @@ fun public_dir ->
  let write name content =
    let p = Filename.concat public_dir name in
    Out_channel.with_open_bin p (fun oc -> Out_channel.output_string oc content);
    p
  in
  let valid_cert_p = write "valid.crt" valid_cert in
  let valid_key_p8_p = write "valid_p8.key" valid_key_p8 in
  let valid_key_p1_p = write "valid_p1.key" valid_key_p1 in
  let bad_pem_p = write "corrupt.crt" "NOT A PEM FILE" in
  let mismatch_key_p = write "mismatch.key" mismatched_key in
  let expired_cert_p = write "expired.crt" expired_cert in
  let expired_key_p = write "expired.key" expired_key in
  let soon_cert_p = write "soon.crt" soon_cert in
  let soon_key_p = write "soon.key" soon_key in
  let future_cert_p = write "future.crt" future_cert in
  let future_key_p = write "future.key" future_key in

  let base = base_valid_env ~public_dir in
  let eval_tls ?(tls_min_days = 14) overrides =
    let pairs = override_env base overrides in
    let source = Camavel.Config.Source.of_assoc pairs in
    Camavel.Config_check.evaluate ~target_env:Camavel.Config.App_env.Production
      ~tls_min_days ~now ~source ~file_exists:disk_file_exists
      ~file_size:disk_file_size ()
  in

  (* 1. Valid PKCS#8 + empty TRUSTED_PROXIES allowed under direct in-app TLS *)
  let r_ok =
    eval_tls
      [
        ("TRUSTED_PROXIES", "");
        ("TLS_CERT_PATH", valid_cert_p);
        ("TLS_KEY_PATH", valid_key_p8_p);
      ]
  in
  Alcotest.(check bool) "valid TLS + empty TRUSTED_PROXIES passes" true r_ok.ok;
  Alcotest.(check string)
    "tls_cert_ok" "tls_cert_ok"
    (find_check r_ok "tls_certificate_preflight").code;
  Alcotest.(check string)
    "trusted_proxies_ok" "trusted_proxies_ok"
    (find_check r_ok "trusted_proxies_cidr").code;

  (* 1b. Valid PKCS#1 RSA key *)
  let r_p1 =
    eval_tls
      [ ("TLS_CERT_PATH", valid_cert_p); ("TLS_KEY_PATH", valid_key_p1_p) ]
  in
  Alcotest.(check bool) "valid PKCS#1 key passes" true r_p1.ok;

  (* 2. Incomplete config *)
  let r_inc = eval_tls [ ("TLS_CERT_PATH", valid_cert_p) ] in
  Alcotest.(check bool) "incomplete fails" false r_inc.ok;
  Alcotest.(check string)
    "tls_config_incomplete" "tls_config_incomplete"
    (find_check r_inc "tls_certificate_preflight").code;

  (* 3. Missing PEM file *)
  let r_miss =
    eval_tls
      [
        ("TLS_CERT_PATH", Filename.concat public_dir "does_not_exist.crt");
        ("TLS_KEY_PATH", valid_key_p8_p);
      ]
  in
  Alcotest.(check bool) "missing cert fails" false r_miss.ok;
  Alcotest.(check string)
    "tls_cert_missing" "tls_cert_missing"
    (find_check r_miss "tls_certificate_preflight").code;

  (* 4. Malformed PEM / DER *)
  let r_bad =
    eval_tls [ ("TLS_CERT_PATH", bad_pem_p); ("TLS_KEY_PATH", valid_key_p8_p) ]
  in
  Alcotest.(check bool) "malformed PEM fails" false r_bad.ok;
  Alcotest.(check string)
    "tls_pem_invalid" "tls_pem_invalid"
    (find_check r_bad "tls_certificate_preflight").code;

  (* 5. Key-to-cert mismatch *)
  let r_mm =
    eval_tls
      [ ("TLS_CERT_PATH", valid_cert_p); ("TLS_KEY_PATH", mismatch_key_p) ]
  in
  Alcotest.(check bool) "key mismatch fails" false r_mm.ok;
  Alcotest.(check string)
    "tls_key_cert_mismatch" "tls_key_cert_mismatch"
    (find_check r_mm "tls_certificate_preflight").code;

  (* 6. Expired certificate *)
  let r_exp =
    eval_tls
      [ ("TLS_CERT_PATH", expired_cert_p); ("TLS_KEY_PATH", expired_key_p) ]
  in
  Alcotest.(check bool) "expired cert fails" false r_exp.ok;
  Alcotest.(check string)
    "tls_cert_expired" "tls_cert_expired"
    (find_check r_exp "tls_certificate_preflight").code;

  (* 7. Not yet valid certificate *)
  let r_fut =
    eval_tls
      [ ("TLS_CERT_PATH", future_cert_p); ("TLS_KEY_PATH", future_key_p) ]
  in
  Alcotest.(check bool) "future cert fails" false r_fut.ok;
  Alcotest.(check string)
    "tls_cert_not_yet_valid" "tls_cert_not_yet_valid"
    (find_check r_fut "tls_certificate_preflight").code;

  (* 8. Expiring within 14 days (5 days remaining) fails at min_days=14, passes at min_days=3 *)
  let r_soon =
    eval_tls ~tls_min_days:14
      [ ("TLS_CERT_PATH", soon_cert_p); ("TLS_KEY_PATH", soon_key_p) ]
  in
  Alcotest.(check bool) "expiring soon fails at 14d" false r_soon.ok;
  Alcotest.(check string)
    "tls_cert_expiring_soon" "tls_cert_expiring_soon"
    (find_check r_soon "tls_certificate_preflight").code;
  let r_soon_ok =
    eval_tls ~tls_min_days:3
      [ ("TLS_CERT_PATH", soon_cert_p); ("TLS_KEY_PATH", soon_key_p) ]
  in
  Alcotest.(check bool) "5d remaining passes at min_days=3" true r_soon_ok.ok

let test_tls_pem_check_direct () =
  let now = Option.get (Ptime.of_date_time ((2026, 6, 1), ((12, 0, 0), 0))) in
  let modulus = String.make 32 '\xab' in
  let exponent = "\x01\x00\x01" in
  let valid_cert, valid_key_p8, valid_key_p1 =
    make_rsa_fixture ~modulus ~exponent
      ~not_before_der:(der_utc_time "260101000000Z")
      ~not_after_der:(der_utc_time "261231235959Z")
  in
  let code_of = function
    | Camavel.Tls_pem_check.Ok _ -> "ok"
    | Error e -> e.code
  in
  let check_code expected result =
    Alcotest.(check string)
      ("TLS preflight code " ^ expected)
      expected (code_of result)
  in
  let verify ?(min_days = 0) cert_pem key_pem =
    Camavel.Tls_pem_check.verify_pem_strings ~cert_pem ~key_pem ~min_days ~now
  in
  check_code "ok" (verify valid_cert valid_key_p8);
  check_code "ok" (verify valid_cert valid_key_p1);

  (* Malformed PEM armor. *)
  check_code "tls_pem_invalid" (verify "" valid_key_p8);
  check_code "tls_pem_invalid" (verify "not a pem" valid_key_p8);
  check_code "tls_pem_invalid"
    (verify "-----BEGIN CERTIFICATE-----\nAAAA\n-----END OTHER-----\n"
       valid_key_p8);
  check_code "tls_pem_invalid"
    (verify "-----BEGIN CERTIFICATE-----\n!!!!\n-----END CERTIFICATE-----\n"
       valid_key_p8);
  check_code "tls_pem_invalid"
    (verify "-----BEGIN CERTIFICATE-----\nAAAA\n" valid_key_p8);
  check_code "tls_pem_invalid"
    (verify "-----BEGIN PRIVATE KEY-----\nAAAA\n-----END PRIVATE KEY-----\n"
       valid_key_p8);

  (* Structurally invalid DER certificates exercise the bounded parser. *)
  let bad_der_cases =
    [
      ("trailing DER bytes", der_seq [ der_int "\x01" ] ^ "\x00");
      ("top-level not a sequence", der_int "\x01");
      ("truncated length", "\x30\x82");
      ("indefinite length", "\x30\x80\x00\x00");
      ("high-tag-number form", "\x1f\x80\x00");
      ("truncated value", "\x30\x03\x02\x01");
      ( "too few tbs fields",
        der_seq [ der_tlv 0xa0 (der_int "\x02"); der_int "\x01" ] );
      ("unknown time tag", der_seq [ der_tlv 0x19 "260101000000Z" ]);
    ]
  in
  List.iter
    (fun (label, der) ->
      check_code "tls_pem_invalid"
        (verify (pem_wrap "CERTIFICATE" der) valid_key_p8);
      ignore label)
    bad_der_cases;

  let rsa_oid = "\x2a\x86\x48\x86\xf7\x0d\x01\x01\x01" in
  let alg_id = der_seq [ der_oid rsa_oid; der_null ] in
  let validity =
    der_seq [ der_utc_time "260101000000Z"; der_utc_time "261231235959Z" ]
  in
  let tbs_with ~spki =
    der_seq
      [
        der_tlv 0xa0 (der_int "\x02");
        der_int "\x01";
        alg_id;
        der_seq [];
        validity;
        der_seq [];
        spki;
      ]
  in
  let cert_from_tbs tbs =
    pem_wrap "CERTIFICATE" (der_seq [ tbs; alg_id; der_bit_string "\x00" ])
  in
  check_code "tls_pem_invalid"
    (verify
       (cert_from_tbs (tbs_with ~spki:(der_seq [ der_int "\x01" ])))
       valid_key_p8);
  check_code "tls_pem_invalid"
    (verify
       (cert_from_tbs
          (tbs_with
             ~spki:
               (der_seq
                  [ der_seq [ der_int "\x01" ]; der_bit_string (der_seq []) ])))
       valid_key_p8);

  (* Invalid private key DER and unsupported key labels. *)
  check_code "tls_pem_invalid"
    (verify valid_cert (pem_wrap "PRIVATE KEY" (der_seq [ der_int "\x01" ])));
  check_code "tls_pem_invalid"
    (verify valid_cert (pem_wrap "RSA PRIVATE KEY" (der_seq [])));
  check_code "tls_pem_invalid"
    (verify valid_cert (pem_wrap "EC PRIVATE KEY" (der_seq [])));
  check_code "tls_pem_invalid"
    (verify valid_cert (pem_wrap "CERTIFICATE" (der_seq [ der_int "\x01" ])));

  (* File-level verification reports missing paths deterministically. *)
  with_temp_vite_public_dir @@ fun public_dir ->
  let cert_path = Filename.concat public_dir "valid.crt" in
  let key_path = Filename.concat public_dir "valid.key" in
  Out_channel.with_open_bin cert_path (fun oc ->
      Out_channel.output_string oc valid_cert);
  Out_channel.with_open_bin key_path (fun oc ->
      Out_channel.output_string oc valid_key_p8);
  (match Camavel.Tls_pem_check.verify ~cert_path ~key_path ~min_days:0 ~now with
  | Ok _ -> ()
  | Error e -> Alcotest.fail ("valid TLS files failed: " ^ e.code));
  (match
     Camavel.Tls_pem_check.verify
       ~cert_path:(Filename.concat public_dir "missing.crt")
       ~key_path ~min_days:0 ~now
   with
  | Error e ->
      Alcotest.(check string) "missing cert code" "tls_cert_missing" e.code
  | Ok _ -> Alcotest.fail "missing cert unexpectedly passed");
  match
    Camavel.Tls_pem_check.verify ~cert_path
      ~key_path:(Filename.concat public_dir "missing.key")
      ~min_days:0 ~now
  with
  | Error e ->
      Alcotest.(check string) "missing key code" "tls_key_missing" e.code
  | Ok _ -> Alcotest.fail "missing key unexpectedly passed"

let test_tls_pem_ec_ed25519_and_other_keys () =
  let now = Option.get (Ptime.of_date_time ((2026, 6, 1), ((12, 0, 0), 0))) in
  let validity =
    der_seq [ der_utc_time "260101000000Z"; der_utc_time "261231235959Z" ]
  in
  let make_cert ~alg_id ~spki =
    let tbs =
      der_seq
        [
          der_tlv 0xa0 (der_int "\x02");
          der_int "\x01";
          alg_id;
          der_seq [];
          validity;
          der_seq [];
          spki;
        ]
    in
    pem_wrap "CERTIFICATE" (der_seq [ tbs; alg_id; der_bit_string "\x00" ])
  in
  let ec_oid = "\x2a\x86\x48\xce\x3d\x02\x01" in
  let curve_oid = "\x2a\x86\x48\xce\x3d\x03\x01\x07" in
  let ed_oid = "\x2b\x65\x70" in
  let ec_point = "\x04" ^ String.make 32 '\x11' in
  let ec_alg = der_seq [ der_oid ec_oid; der_oid curve_oid ] in
  let ec_spki = der_seq [ ec_alg; der_bit_string ec_point ] in
  let ec_cert = make_cert ~alg_id:ec_alg ~spki:ec_spki in
  let ec_sec1 =
    der_seq
      [
        der_int "\x01";
        der_tlv 0x04 (String.make 32 '\x22');
        der_tlv 0xa0 (der_oid curve_oid);
        der_tlv 0xa1 (der_bit_string ec_point);
      ]
  in
  let ec_key = pem_wrap "EC PRIVATE KEY" ec_sec1 in
  let ec_pkcs8 =
    pem_wrap "PRIVATE KEY"
      (der_seq [ der_int "\x00"; ec_alg; der_tlv 0x04 ec_sec1 ])
  in
  let check_code expected result =
    match result with
    | Camavel.Tls_pem_check.Ok _ ->
        Alcotest.(check string)
          ("TLS code " ^ expected) expected
          (if expected = "ok" then "ok" else "unexpected-ok")
    | Error e ->
        Alcotest.(check string) ("TLS code " ^ expected) expected e.code
  in
  let verify cert key =
    Camavel.Tls_pem_check.verify_pem_strings ~cert_pem:cert ~key_pem:key
      ~min_days:0 ~now
  in
  check_code "ok" (verify ec_cert ec_key);
  check_code "ok" (verify ec_cert ec_pkcs8);
  let other_curve_sec1 =
    der_seq
      [
        der_int "\x01";
        der_tlv 0x04 (String.make 32 '\x33');
        der_tlv 0xa0 (der_oid "\x2a\x86\x48\xce\x3d\x03\x01\x08");
        der_tlv 0xa1 (der_bit_string ec_point);
      ]
  in
  check_code "tls_key_cert_mismatch"
    (verify ec_cert (pem_wrap "EC PRIVATE KEY" other_curve_sec1));

  let ed_alg = der_seq [ der_oid ed_oid ] in
  let ed_spki = der_seq [ ed_alg; der_bit_string (String.make 32 '\x44') ] in
  let ed_cert = make_cert ~alg_id:ed_alg ~spki:ed_spki in
  let ed_key =
    pem_wrap "PRIVATE KEY"
      (der_seq
         [
           der_int "\x00";
           ed_alg;
           der_tlv 0x04 (der_tlv 0x04 (String.make 32 '\x55'));
         ])
  in
  check_code "ok" (verify ed_cert ed_key);
  let bad_ed_key =
    pem_wrap "PRIVATE KEY"
      (der_seq [ der_int "\x00"; ed_alg; der_tlv 0x04 (der_tlv 0x04 "short") ])
  in
  check_code "tls_pem_invalid" (verify ed_cert bad_ed_key);

  let other_oid = "\x2a\x03\x04" in
  let other_alg = der_seq [ der_oid other_oid ] in
  let other_spki = der_seq [ other_alg; der_bit_string "opaque" ] in
  let other_cert = make_cert ~alg_id:other_alg ~spki:other_spki in
  let other_key =
    pem_wrap "PRIVATE KEY"
      (der_seq [ der_int "\x00"; other_alg; der_tlv 0x04 "secret" ])
  in
  check_code "ok" (verify other_cert other_key)

let test_ipv6_origin_normalization () =
  let base = base_valid_env ~public_dir:"public" in
  let pairs =
    override_env base
      [
        ("APP_URL", "https://[2001:db8::1]:8443");
        ("ALLOWED_ORIGINS", "https://[2001:db8::1]:8443");
      ]
  in
  match Camavel.Config.decode (Camavel.Config.Source.of_assoc pairs) with
  | Error issues ->
      Alcotest.fail
        ("Expected valid IPv6 configuration: "
        ^ Camavel.Config.Boot_error.to_human_string issues)
  | Ok cfg ->
      Alcotest.(check string)
        "APP_URL keeps IPv6 brackets" "https://[2001:db8::1]:8443" cfg.app_url;
      Alcotest.(check bool)
        "ALLOWED_ORIGINS keeps IPv6 brackets" true
        (List.mem "https://[2001:db8::1]:8443" cfg.allowed_origins);
      Alcotest.(check (option string))
        "CSRF origin normalization keeps IPv6 brackets"
        (Some "https://[2001:db8::1]:8443")
        (Camavel_http.Csrf.normalize_origin "https://[2001:db8::1]:8443")

let () =
  Alcotest.run "test_config_check"
    [
      ( "Config_check",
        [
          Alcotest.test_case "IPv6 origin normalization" `Quick
            test_ipv6_origin_normalization;
          Alcotest.test_case "valid production config and secret redaction"
            `Quick test_valid_production_and_secret_redaction;
          Alcotest.test_case "deterministic failure matrix across all 6 checks"
            `Quick test_failure_matrix_all_six_checks;
          Alcotest.test_case "500 QCheck2 entropy and CIDR cases" `Quick
            test_qcheck_entropy_and_cidr_500;
          Alcotest.test_case "Inertia history encryption and SSR URL validation"
            `Quick test_inertia_ssr_and_history_config;
          Alcotest.test_case "TLS PEM/DER preflight failure matrix" `Quick
            test_tls_certificate_preflight_matrix;
          Alcotest.test_case "production driver guard branches" `Quick
            test_production_driver_guards;
          Alcotest.test_case "TLS PEM parser direct malformed matrix" `Quick
            test_tls_pem_check_direct;
          Alcotest.test_case "EC, Ed25519, and opaque key verification" `Quick
            test_tls_pem_ec_ed25519_and_other_keys;
        ] );
    ]
