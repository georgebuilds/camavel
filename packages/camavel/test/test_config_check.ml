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
  Alcotest.(check int) "6 checks emitted" 6 (List.length report.checks);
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

let () =
  Alcotest.run "test_config_check"
    [
      ( "Config_check",
        [
          Alcotest.test_case "valid production config and secret redaction"
            `Quick test_valid_production_and_secret_redaction;
          Alcotest.test_case "deterministic failure matrix across all 6 checks"
            `Quick test_failure_matrix_all_six_checks;
          Alcotest.test_case "500 QCheck2 entropy and CIDR cases" `Quick
            test_qcheck_entropy_and_cidr_500;
          Alcotest.test_case "Inertia history encryption and SSR URL validation"
            `Quick test_inertia_ssr_and_history_config;
        ] );
    ]
