let contains_substring ~sub s =
  let sub_len = String.length sub in
  let s_len = String.length s in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s i sub_len = sub then true
      else loop (i + 1)
    in
    loop 0

let run_qcheck _name prop = QCheck2.Test.check_exn prop
let valid_raw_key = "0123456789abcdef0123456789abcdef"

(* ---- Secret suite ---- *)

let test_secret_decode_and_redaction () =
  let b64_std = "base64:" ^ Base64.encode_string ~pad:true valid_raw_key in
  let b64_url =
    "base64:"
    ^ Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
        valid_raw_key
  in
  let hex_key =
    let buf = Buffer.create 68 in
    Buffer.add_string buf "hex:";
    String.iter
      (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
      valid_raw_key;
    Buffer.contents buf
  in
  let s_raw = Result.get_ok (Camavel.Secret.decode_app_key valid_raw_key) in
  let s_b64 = Result.get_ok (Camavel.Secret.decode_app_key b64_std) in
  let s_url = Result.get_ok (Camavel.Secret.decode_app_key b64_url) in
  let s_hex = Result.get_ok (Camavel.Secret.decode_app_key hex_key) in
  Alcotest.(check int) "byte_length is 32" 32 (Camavel.Secret.byte_length s_raw);
  Alcotest.(check bool) "raw = b64" true (Camavel.Secret.equal s_raw s_b64);
  Alcotest.(check bool) "raw = b64url" true (Camavel.Secret.equal s_raw s_url);
  Alcotest.(check bool) "raw = hex" true (Camavel.Secret.equal s_raw s_hex);
  let other =
    Result.get_ok
      (Camavel.Secret.decode_app_key "fedcba9876543210fedcba9876543210")
  in
  Alcotest.(check bool)
    "distinct secrets unequal" false
    (Camavel.Secret.equal s_raw other);
  let printed = Format.asprintf "%a" Camavel.Secret.pp s_raw in
  Alcotest.(check string) "pp prints <REDACTED>" "<REDACTED>" printed;
  Alcotest.(check bool)
    "pp does not leak key" false
    (contains_substring ~sub:"01234567" printed);
  (* Error cases must not echo raw input *)
  let short_input = "too-short-secret-16b" in
  (match Camavel.Secret.decode_app_key short_input with
  | Error (`Too_short { decoded_bytes; min_bytes }) ->
      Alcotest.(check int) "decoded_bytes" 20 decoded_bytes;
      Alcotest.(check int) "min_bytes" 32 min_bytes;
      let msg =
        Camavel.Secret.decode_error_to_string
          (`Too_short { decoded_bytes; min_bytes })
      in
      Alcotest.(check bool)
        "error does not echo input" false
        (contains_substring ~sub:short_input msg)
  | _ -> Alcotest.fail "Expected Too_short");
  Alcotest.(check bool)
    "empty rejected" true
    (Camavel.Secret.decode_app_key "   " = Error `Empty);
  Alcotest.(check bool)
    "invalid base64 rejected" true
    (Camavel.Secret.decode_app_key "base64:!!!not-base64!!!"
    = Error `Invalid_base64);
  Alcotest.(check bool)
    "invalid hex rejected" true
    (Camavel.Secret.decode_app_key "hex:zzzz" = Error `Invalid_hex);
  Alcotest.(check bool)
    "of_nonempty_token accepts short token" true
    (Result.is_ok (Camavel.Secret.of_nonempty_token "tok_short"));
  Alcotest.(check bool)
    "of_nonempty_token rejects empty" true
    (Camavel.Secret.of_nonempty_token "" = Error `Empty)

let test_secret_hkdf_subkeys () =
  let secret = Result.get_ok (Camavel.Secret.decode_app_key valid_raw_key) in
  let k1 =
    Camavel.Secret.derive_subkey secret ~context:"camavel.session.v1"
      ~bytes_len:32
  in
  let k1_again =
    Camavel.Secret.derive_subkey secret ~context:"camavel.session.v1"
      ~bytes_len:32
  in
  let k2 =
    Camavel.Secret.derive_subkey secret ~context:"camavel.csrf.v1" ~bytes_len:32
  in
  Alcotest.(check int) "subkey len" 32 (String.length k1);
  Alcotest.(check string) "deterministic HKDF" k1 k1_again;
  Alcotest.(check bool) "domain separation" false (String.equal k1 k2);
  let raised_zero =
    try
      ignore (Camavel.Secret.derive_subkey secret ~context:"x" ~bytes_len:0);
      false
    with Invalid_argument _ -> true
  in
  let raised_large =
    try
      ignore (Camavel.Secret.derive_subkey secret ~context:"x" ~bytes_len:8161);
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool) "bytes_len=0 raises Invalid_argument" true raised_zero;
  Alcotest.(check bool)
    "bytes_len=8161 raises Invalid_argument" true raised_large

(* ---- Config_loader suite ---- *)

let test_dotenv_parsing_and_overlay () =
  let dotenv_text =
    {|
# Leading comment
APP_NAME=FromDotenv # inline comment
export PORT=9001
QUOTED_SINGLE='raw \n literal'
QUOTED_DOUBLE="line1\nline2\t\"ok\""
DATABASE_URL=sqlite3://storage/from_dotenv.sqlite3
APP_KEY=0123456789abcdef0123456789abcdef
|}
  in
  let pairs = Result.get_ok (Camavel.Dotenv.parse_string dotenv_text) in
  Alcotest.(check (option string))
    "unquoted inline comment stripped" (Some "FromDotenv")
    (List.assoc_opt "APP_NAME" pairs);
  Alcotest.(check (option string))
    "export prefix parsed" (Some "9001")
    (List.assoc_opt "PORT" pairs);
  Alcotest.(check (option string))
    "single-quoted literal" (Some "raw \\n literal")
    (List.assoc_opt "QUOTED_SINGLE" pairs);
  Alcotest.(check (option string))
    "double-quoted escapes" (Some "line1\nline2\t\"ok\"")
    (List.assoc_opt "QUOTED_DOUBLE" pairs);
  (* Process env overrides dotenv; explicit empty string shadows dotenv *)
  let env_overrides = [ ("APP_NAME", "FromProcess"); ("DATABASE_URL", "") ] in
  let src = Camavel.Config.Source.of_assoc ~dotenv:pairs env_overrides in
  Alcotest.(check (option string))
    "process env wins" (Some "FromProcess")
    (Camavel.Config.Source.get src "APP_NAME");
  Alcotest.(check (option string))
    "explicit empty string shadows dotenv" (Some "")
    (Camavel.Config.Source.get src "DATABASE_URL");
  Alcotest.(check (option string))
    "dotenv fallback when absent from env" (Some "9001")
    (Camavel.Config.Source.get src "PORT");
  (* Dotenv parse errors never echo raw values *)
  let secret_val = "ULTRA_SECRET_DO_NOT_ECHO" in
  match
    Camavel.Dotenv.parse_string
      ("BAD_QUOTE=\"" ^ secret_val ^ "\nNO_EQUALS_LINE")
  with
  | Ok _ -> Alcotest.fail "Expected dotenv parse errors"
  | Error errs ->
      Alcotest.(check int) "accumulated 2 dotenv errors" 2 (List.length errs);
      let rendered =
        String.concat "\n"
          (List.map (Format.asprintf "%a" Camavel.Dotenv.pp_parse_error) errs)
      in
      Alcotest.(check bool)
        "dotenv error does not echo raw secret" false
        (contains_substring ~sub:secret_val rendered)

let test_config_applicative_accumulation () =
  let bad_secret = "s3cr3t_db_pw_99" in
  let bad_token = "tok_999_secret" in
  let env_map =
    [
      ("APP_ENV", "staging");
      ("APP_KEY", "short_key_secret");
      ("PORT", "99999");
      ( "DATABASE_URL",
        Printf.sprintf "mysql://admin:%s@db.internal/app?token=%s" bad_secret
          bad_token );
      ("REQUEST_DEADLINE_SECONDS", "-5.0");
    ]
  in
  let src = Camavel.Config.Source.of_assoc env_map in
  match Camavel.Config.decode src with
  | Ok _ -> Alcotest.fail "Expected configuration boot errors"
  | Error issues ->
      Alcotest.(check int) "all 5 issues accumulated" 5 (List.length issues);
      let keys =
        List.map (fun (i : Camavel.Config.Boot_error.issue) -> i.key) issues
      in
      List.iter
        (fun k ->
          Alcotest.(check bool)
            ("contains issue for " ^ k)
            true (List.mem k keys))
        [
          "APP_ENV";
          "APP_KEY";
          "PORT";
          "DATABASE_URL";
          "REQUEST_DEADLINE_SECONDS";
        ];
      let json = Camavel.Config.Boot_error.to_yojson issues in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "schemaVersion is 1" 1
        (member "schemaVersion" json |> to_int);
      Alcotest.(check string)
        "status is error" "error"
        (member "status" json |> to_string);
      Alcotest.(check string)
        "error is invalid_configuration" "invalid_configuration"
        (member "error" json |> to_string);
      Alcotest.(check int)
        "issueCount is 5" 5
        (member "issueCount" json |> to_int);
      let json_str = Yojson.Safe.to_string json in
      let human_str = Camavel.Config.Boot_error.to_human_string issues in
      List.iter
        (fun secret ->
          Alcotest.(check bool)
            ("json hides " ^ secret) false
            (contains_substring ~sub:secret json_str);
          Alcotest.(check bool)
            ("human hides " ^ secret) false
            (contains_substring ~sub:secret human_str))
        [ "short_key_secret"; bad_secret; bad_token ];
      Alcotest.(check bool)
        "redacted marker present" true
        (contains_substring ~sub:"<REDACTED>" json_str)

let test_config_load_from_eio_fs_and_pp_redaction () =
  Camavel_test.Env_mock.with_mock_env @@ fun h ->
  let dotenv_content =
    Printf.sprintf
      "APP_NAME=CamavelDemo\n\
       APP_KEY=%s\n\
       DATABASE_URL=postgresql://alice:topsecretpw@10.0.1.15:5432/prod?sslpassword=certpw\n\
       PORT=8088\n"
      valid_raw_key
  in
  Eio.Path.save ~create:(`Or_truncate 0o600)
    Eio.Path.(h.temp_dir / ".env")
    dotenv_content;
  let cfg =
    Result.get_ok
      (Camavel.Config.load ~fs:h.temp_dir
         ~env:(fun k -> if k = "APP_NAME" then Some "OverrideName" else None)
         ())
  in
  Alcotest.(check string) "env overrides dotenv" "OverrideName" cfg.app_name;
  Alcotest.(check int) "port from dotenv" 8088 cfg.port;
  let rendered = Format.asprintf "%a" Camavel.Config.pp cfg in
  Alcotest.(check bool)
    "pp hides app_key" false
    (contains_substring ~sub:valid_raw_key rendered);
  Alcotest.(check bool)
    "pp hides db password" false
    (contains_substring ~sub:"topsecretpw" rendered);
  Alcotest.(check bool)
    "pp hides sslpassword" false
    (contains_substring ~sub:"certpw" rendered);
  Alcotest.(check bool)
    "pp prints <REDACTED>" true
    (contains_substring ~sub:"<REDACTED>" rendered)

(* ---- Prod_honesty suite ---- *)

let test_prod_honesty_gate () =
  let base_prod =
    [
      ("APP_ENV", "production");
      ("APP_KEY", valid_raw_key);
      ("APP_URL", "https://publish.example.com");
    ]
  in
  (* 1. Omitted DATABASE_URL fails closed in production *)
  (match Camavel.Config.decode (Camavel.Config.Source.of_assoc base_prod) with
  | Ok _ -> Alcotest.fail "Expected omitted DATABASE_URL to fail in production"
  | Error issues ->
      Alcotest.(check bool)
        "code is sqlite_disallowed_in_production" true
        (List.exists
           (fun (i : Camavel.Config.Boot_error.issue) ->
             i.key = "DATABASE_URL"
             && i.code = "sqlite_disallowed_in_production")
           issues));
  (* 2. Explicit SQLite fails closed in production without opt-in *)
  (match
     Camavel.Config.decode
       (Camavel.Config.Source.of_assoc
          (("DATABASE_URL", "sqlite3:///var/db/app.sqlite3") :: base_prod))
   with
  | Ok _ -> Alcotest.fail "Expected explicit SQLite to fail in production"
  | Error issues ->
      Alcotest.(check bool)
        "explicit sqlite rejected with sqlite_disallowed_in_production" true
        (List.exists
           (fun (i : Camavel.Config.Boot_error.issue) ->
             i.key = "DATABASE_URL"
             && i.code = "sqlite_disallowed_in_production")
           issues));
  (* 3. Explicit opt-in unlocks SQLite in production *)
  let cfg_opt_in =
    Result.get_ok
      (Camavel.Config.decode
         (Camavel.Config.Source.of_assoc
            (("DATABASE_URL", "sqlite3:///var/db/app.sqlite3")
            :: ("CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION", "true")
            :: base_prod)))
  in
  Alcotest.(check bool)
    "opt-in flag true" true cfg_opt_in.allow_sqlite_in_production;
  Alcotest.(check bool)
    "dialect sqlite" true
    (Camavel_db.Database_url.dialect cfg_opt_in.database_url
    = Camavel_db.Dialect.Sqlite);
  (* 4. PostgreSQL succeeds in production with secure cookies default true *)
  let cfg_pg =
    Result.get_ok
      (Camavel.Config.decode
         (Camavel.Config.Source.of_assoc
            (("DATABASE_URL", "postgresql://app:pw@10.0.1.15:5432/camavel_prod")
            :: base_prod)))
  in
  Alcotest.(check bool) "secure_cookies default true" true cfg_pg.secure_cookies;
  Alcotest.(check int) "pg pool max size default 10" 10 cfg_pg.db_pool_max_size;
  (* 5. Insecure cookies rejected in production on https URL *)
  (match
     Camavel.Config.decode
       (Camavel.Config.Source.of_assoc
          (("DATABASE_URL", "postgresql://app:pw@10.0.1.15:5432/camavel_prod")
          :: ("APP_SECURE_COOKIES", "false")
          :: base_prod))
   with
  | Ok _ -> Alcotest.fail "Expected insecure cookies in production to fail"
  | Error issues ->
      Alcotest.(check bool)
        "insecure_cookies_in_production reported" true
        (List.exists
           (fun (i : Camavel.Config.Boot_error.issue) ->
             i.key = "APP_SECURE_COOKIES"
             && i.code = "insecure_cookies_in_production")
           issues));
  (* 6. Invalid HOST fails closed with invalid_bind_host; valid literals decode *)
  (match
     Camavel.Config.decode
       (Camavel.Config.Source.of_assoc
          [ ("APP_KEY", valid_raw_key); ("HOST", "not-an-ip-host") ])
   with
  | Ok _ -> Alcotest.fail "Expected invalid HOST to fail closed"
  | Error issues ->
      Alcotest.(check bool)
        "invalid_bind_host reported" true
        (List.exists
           (fun (i : Camavel.Config.Boot_error.issue) ->
             i.key = "HOST" && i.code = "invalid_bind_host")
           issues));
  List.iter
    (fun valid_host ->
      let cfg =
        Result.get_ok
          (Camavel.Config.decode
             (Camavel.Config.Source.of_assoc
                [ ("APP_KEY", valid_raw_key); ("HOST", valid_host) ]))
      in
      Alcotest.(check bool)
        ("valid host decoded: " ^ valid_host)
        true
        (String.length cfg.host > 0))
    [ "127.0.0.1"; "0.0.0.0"; "::1"; "[::1]"; "localhost" ]

(* ---- Config_fingerprint suite ---- *)

let test_config_fingerprint_invariance_and_sensitivity () =
  let decode_env extra =
    let base =
      [
        ("APP_ENV", "production");
        ("APP_URL", "https://publish.example.com");
        ("APP_KEY", valid_raw_key);
        ( "DATABASE_URL",
          "postgresql://alice:pw_one@10.0.1.15:5432/camavel_prod?sslmode=require&sslpassword=cert1"
        );
        ("ALLOWED_ORIGINS", "https://b.example.com,https://a.example.com");
      ]
    in
    let merged =
      List.fold_left
        (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc)
        base extra
    in
    Result.get_ok
      (Camavel.Config.decode (Camavel.Config.Source.of_assoc merged))
  in
  let c1 = decode_env [] in
  let fp1 = Camavel.Config.fingerprint c1 in
  Alcotest.(check int) "fingerprint is 64-char hex" 64 (String.length fp1);
  (* Rotating APP_KEY, DB user/password, sslpassword, and permuting origins keeps fingerprint identical *)
  let c2 =
    decode_env
      [
        ("APP_KEY", "fedcba9876543210fedcba9876543210");
        ( "DATABASE_URL",
          "postgres://bob:completely_different_pw@10.0.1.15:5432/camavel_prod?sslpassword=cert2&sslmode=require"
        );
        ( "ALLOWED_ORIGINS",
          "https://a.example.com,https://b.example.com,https://a.example.com" );
      ]
  in
  let fp2 = Camavel.Config.fingerprint c2 in
  Alcotest.(check string)
    "invariant across secret rotation and origin order" fp1 fp2;
  (* Mutating any non-secret field changes fingerprint *)
  let c_port = decode_env [ ("PORT", "9090") ] in
  let c_timeout = decode_env [ ("REQUEST_DEADLINE_SECONDS", "45.0") ] in
  let c_asset = decode_env [ ("ASSET_VERSION", "v2") ] in
  Alcotest.(check bool)
    "port mutation changes fingerprint" false
    (String.equal fp1 (Camavel.Config.fingerprint c_port));
  Alcotest.(check bool)
    "timeout mutation changes fingerprint" false
    (String.equal fp1 (Camavel.Config.fingerprint c_timeout));
  Alcotest.(check bool)
    "asset_version mutation changes fingerprint" false
    (String.equal fp1 (Camavel.Config.fingerprint c_asset))

(* ---- Validation suite ---- *)

let test_validation_applicative_and_unification () =
  (* Definitional type unification with Camavel_http.Field_errors.t *)
  let (_ : Camavel_http.Field_errors.t) =
    Camavel.Validation.Field_errors.empty
  in
  let open Camavel.Validation.Syntax in
  let combined =
    let+ a = Camavel.Validation.error "email" "required"
    and+ b = Camavel.Validation.error "email" "must contain @"
    and+ c = Camavel.Validation.int_range ~field:"age" ~min:18 ~max:120 "12"
    and+ d = Camavel.Validation.bool_string ~field:"active" "maybe" in
    (a, b, c, d)
  in
  match combined with
  | Ok _ -> Alcotest.fail "Expected accumulated validation errors"
  | Error errs ->
      Alcotest.(check int)
        "3 distinct fields" 3
        (Camavel.Validation.Field_errors.field_count errs);
      Alcotest.(check int)
        "4 total errors" 4
        (Camavel.Validation.Field_errors.error_count errs);
      Alcotest.(check (list string))
        "insertion order preserved per field"
        [ "required"; "must contain @" ]
        (Camavel.Validation.Field_errors.get "email" errs);
      let prefixed = Camavel.Validation.Field_errors.prefix "user" errs in
      Alcotest.(check (option string))
        "prefixed first error" (Some "required")
        (Camavel.Validation.Field_errors.first "user.email" prefixed)

let test_validation_qcheck_500 () =
  let gen_field =
    QCheck2.Gen.(string_size ~gen:(char_range 'a' 'z') (int_range 1 12))
  in
  let gen_msg =
    QCheck2.Gen.(string_size ~gen:(char_range ' ' '~') (int_range 1 24))
  in
  let gen_entries =
    QCheck2.Gen.(
      list_size (int_range 0 8)
        (pair gen_field (list_size (int_range 1 4) gen_msg)))
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"Field_errors Yojson roundtrip"
      gen_entries (fun pairs ->
        let fe = Camavel.Validation.Field_errors.of_assoc pairs in
        let json = Camavel.Validation.Field_errors.to_yojson fe in
        match Camavel.Validation.Field_errors.of_yojson json with
        | Ok fe2 ->
            Camavel.Validation.Field_errors.equal fe fe2
            && Camavel.Validation.Field_errors.field_count fe
               = Camavel.Validation.Field_errors.field_count fe2
            && Camavel.Validation.Field_errors.error_count fe
               = Camavel.Validation.Field_errors.error_count fe2
        | Error _ -> false)
  in
  run_qcheck "Field_errors Yojson roundtrip (500 cases)" prop

(* ---- Services_and_env suite ---- *)

let test_production_requires_mail_transport () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  let flag = "CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION" in
  let config =
    {
      (Camavel.Config.make_test ()) with
      app_env = Camavel.Config.App_env.Production;
    }
  in
  let driver_name ?mail () =
    Eio_main.run @@ fun stdenv ->
    Eio.Switch.run @@ fun sw ->
    Camavel.Env.with_live ~sw ~stdenv ~config ?mail (fun env ->
        env.mail.driver_name)
  in
  let relay =
    Camavel.Mail.Driver.make ~driver_name:"relay" ~send:(fun _ ->
        Error `Empty_recipients)
  in
  Fun.protect
    ~finally:(fun () -> Unix.putenv flag "")
    (fun () ->
      Unix.putenv flag "false";
      (match driver_name () with
      | _ -> Alcotest.fail "production started without a mail transport"
      | exception Camavel.Env.Mail_transport_required message ->
          List.iter
            (fun fragment ->
              Alcotest.(check bool)
                ("message names " ^ fragment)
                true
                (contains_substring ~sub:fragment message))
            [
              "opam install camavel_driver_smtp camavel_driver_tls";
              "app/mail/mail_transport.ml";
              "CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true";
            ]);
      Alcotest.(check string)
        "an installed transport starts" "relay"
        (driver_name ~mail:relay ());
      Unix.putenv flag "true";
      Alcotest.(check string)
        "explicit capture starts" "capture" (driver_name ()))

let test_services_and_live_env () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let root_fs = Eio.Stdenv.fs stdenv in
  let tmp_name =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_core_srv_%d" (Unix.getpid ()))
  in
  let tmp_dir = Eio.Path.(root_fs / tmp_name) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;
  Fun.protect
    ~finally:(fun () ->
      try Eio.Path.rmtree ~missing_ok:true tmp_dir with _ -> ())
    (fun () ->
      let cfg =
        {
          (Camavel.Config.make_test ()) with
          storage_local_root = Filename.concat tmp_name "storage";
          mail_capture_dir = Filename.concat tmp_name "mail";
        }
      in
      Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
          (* 1. Executor_pool *)
          let computed =
            Eio.Executor_pool.submit_exn env.executor_pool ~weight:0.5
              (fun () -> 21 * 2)
          in
          Alcotest.(check int) "executor_pool submit_exn" 42 computed;
          (* 2. Asset version atomic *)
          Alcotest.(check string)
            "initial asset version" "test"
            (Camavel.Env.current_asset_version env);
          Camavel.Env.set_asset_version env "v2-sha";
          Alcotest.(check string)
            "updated asset version" "v2-sha"
            (Camavel.Env.current_asset_version env);
          (* 3. Local mail capture *)
          let local_mail =
            Camavel.Mail.capture_local ~fs:tmp_dir ~clock:env.clock ~dir:"mail"
          in
          let msg : Camavel.Mail.message =
            {
              from_ = { name = Some "Camavel"; email = "noreply@camavel.local" };
              to_ = [ { name = Some "Ada"; email = "ada@example.com" } ];
              cc = [];
              bcc = [];
              reply_to = None;
              subject = "Welcome";
              html_body = Some "<p>Hello</p>";
              text_body = "Hello";
              headers = [ ("X-Test", "1") ];
              idempotency_key = Some "idem-1";
            }
          in
          let receipt = Result.get_ok (local_mail.send msg) in
          let captured =
            Result.get_ok
              (Camavel.Mail.Capture_driver.list ~fs:tmp_dir ~dir:"mail")
          in
          Alcotest.(check int) "1 captured mail entry" 1 (List.length captured);
          let entry = List.hd captured in
          Alcotest.(check string)
            "receipt message_id matches entry" receipt.message_id
            entry.message_id;
          let mail_file = Eio.Path.(tmp_dir / "mail" / (entry.id ^ ".json")) in
          let eml_file = Eio.Path.(tmp_dir / "mail" / (entry.id ^ ".eml")) in
          Alcotest.(check bool)
            "captured mail json file exists" true
            (Eio.Path.is_file mail_file);
          Alcotest.(check bool)
            "captured mail eml file exists" true
            (Eio.Path.is_file eml_file);
          let parsed = Yojson.Safe.from_string (Eio.Path.load mail_file) in
          Alcotest.(check string)
            "captured subject" "Welcome"
            Yojson.Safe.Util.(member "subject" parsed |> to_string);
          (* 4. Local disk storage: atomic write, SHA-256, quota, traversal guard *)
          let disk =
            Camavel.Storage.local_disk ~fs:tmp_dir ~clock:env.clock
              ~root:"storage"
          in
          List.iter
            (fun bad_key ->
              match disk.put ~key:bad_key ~content_type:"text/plain" "x" with
              | Error (`Invalid_key _) -> ()
              | _ ->
                  Alcotest.fail
                    (Printf.sprintf "Expected Invalid_key for %S" bad_key))
            [
              "";
              "/etc/passwd";
              "../escape.txt";
              "posts/../../escape.txt";
              "posts/./x.txt";
              "posts\\win.txt";
              "bad\000key.txt";
              "trailing/";
              "a//b.txt";
              ".hidden/file.txt";
              "a/b/c/d/e/f/g/h/i";
              String.make 121 'a';
              String.make 513 'a';
            ];
          (try
             ignore (Camavel.Storage.Key.generate ~namespace:".bad" ());
             Alcotest.fail "Key.generate accepted a dot namespace"
           with Invalid_argument _ -> ());
          let payload = "Hello atomic Camavel storage!" in
          let meta =
            Result.get_ok
              (disk.put ~key:"uploads/hello.txt" ~content_type:"text/plain"
                 payload)
          in
          let expected_sha =
            Digestif.SHA256.(digest_string payload |> to_hex)
          in
          Alcotest.(check string) "sha256 matches" expected_sha meta.sha256_hex;
          Alcotest.(check int64)
            "size_bytes matches"
            (Int64.of_int (String.length payload))
            meta.size_bytes;
          let got_data, got_meta =
            Result.get_ok (disk.get ~key:"uploads/hello.txt")
          in
          Alcotest.(check string) "get payload" payload got_data;
          Alcotest.(check string)
            "get content_type" "text/plain" got_meta.content_type;
          let streamed =
            Result.get_ok
              (disk.with_stream ~key:"uploads/hello.txt" (fun src _ ->
                   let buf = Buffer.create 64 in
                   Eio.Flow.copy src (Eio.Flow.buffer_sink buf);
                   Buffer.contents buf))
          in
          Alcotest.(check string) "with_stream matches" payload streamed;
          (* Quota exceeded leaves no file behind *)
          let big_src = Eio.Flow.string_source (String.make 1024 'a') in
          (match
             disk.put_stream ~key:"uploads/too_big.bin"
               ~content_type:"application/octet-stream" ~max_bytes:128L
               (big_src :> Eio.Flow.source_ty Eio.Resource.t)
           with
          | Error (`Quota_exceeded 128L) -> ()
          | _ -> Alcotest.fail "Expected Quota_exceeded");
          Alcotest.(check bool)
            "over-quota file not persisted" false
            (Result.get_ok (disk.exists ~key:"uploads/too_big.bin"));
          (* 5. In-memory cache *)
          env.cache.put ~key:"k1" ~ttl_s:60.0 "v1";
          Alcotest.(check (option string))
            "cache hit" (Some "v1") (env.cache.get ~key:"k1");
          let calls = ref 0 in
          let r1 =
            env.cache.remember ~key:"rem" ~ttl_s:60.0 (fun () ->
                incr calls;
                "computed")
          in
          let r2 =
            env.cache.remember ~key:"rem" ~ttl_s:60.0 (fun () ->
                incr calls;
                "should-not-run")
          in
          Alcotest.(check string) "remember first" "computed" r1;
          Alcotest.(check string) "remember cached" "computed" r2;
          Alcotest.(check int) "compute ran once" 1 !calls;
          let n1 = env.cache.increment ~key:"ctr" ~by:2L ~ttl_s:60.0 in
          let n2 = env.cache.increment ~key:"ctr" ~by:3L ~ttl_s:60.0 in
          Alcotest.(check int64) "increment 1" 2L n1;
          Alcotest.(check int64) "increment 2" 5L n2;
          env.cache.forget ~key:"k1";
          Alcotest.(check (option string))
            "cache forget" None (env.cache.get ~key:"k1")))

(* ---- Shutdown_sigterm suite ---- *)

let test_shutdown_sigterm_and_drain () =
  Eio_main.run @@ fun stdenv ->
  let clock = Eio.Stdenv.clock stdenv in
  let wakeup_ms = ref 9999.0 in
  let inflight_completed = ref false in
  let overrun_cancelled = ref false in
  Eio.Switch.run (fun sw ->
      Camavel.Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:true
        ~drain_timeout_s:0.20 (fun sd ->
          Alcotest.(check bool)
            "not draining initially" false
            (Camavel.Shutdown.is_draining sd);
          Alcotest.(check bool)
            "reason Running initially" true
            (Camavel.Shutdown.reason sd = Camavel.Shutdown.Running);
          let sent_at = ref 0.0 in
          Eio.Fiber.both
            (fun () ->
              Eio.Promise.await (Camavel.Shutdown.stop_promise sd);
              let woke_at = Unix.gettimeofday () in
              wakeup_ms := (woke_at -. !sent_at) *. 1000.0)
            (fun () ->
              Eio.Time.sleep clock 0.015;
              sent_at := Unix.gettimeofday ();
              Unix.kill (Unix.getpid ()) Sys.sigterm);
          Alcotest.(check bool)
            "is_draining flipped true" true
            (Camavel.Shutdown.is_draining sd);
          Alcotest.(check bool)
            "reason is Signal sigterm" true
            (Camavel.Shutdown.reason sd = Camavel.Shutdown.Signal Sys.sigterm);
          Alcotest.(check bool)
            (Printf.sprintf "SIGTERM woke idle fiber within 500ms (got %.2fms)"
               !wakeup_ms)
            true (!wakeup_ms < 500.0);
          (* Bounded in-flight completion vs overrun cancellation *)
          let fast_ok =
            match
              Eio.Time.with_timeout clock (Camavel.Shutdown.drain_timeout_s sd)
                (fun () ->
                  Eio.Time.sleep clock 0.02;
                  inflight_completed := true;
                  Ok ())
            with
            | Ok () -> true
            | Error `Timeout -> false
          in
          Alcotest.(check bool)
            "in-flight work finished in budget" true
            (fast_ok && !inflight_completed);
          (match
             Eio.Time.with_timeout clock 0.04 (fun () ->
                 Fun.protect
                   ~finally:(fun () -> overrun_cancelled := true)
                   (fun () ->
                     Eio.Time.sleep clock 5.0;
                     Ok ()))
           with
          | Error `Timeout -> ()
          | Ok () -> Alcotest.fail "Expected overrun work to time out");
          Alcotest.(check bool)
            "overrun work cancelled cleanly" true !overrun_cancelled;
          (* Bounded drain hooks *)
          let outcomes =
            Camavel.Shutdown.run_drain_hooks sd ~clock
              [
                ("fast_hook", fun ~timeout_s:_ -> Eio.Time.sleep clock 0.01);
                ( "failing_hook",
                  fun ~timeout_s:_ -> failwith "simulated hook failure" );
                ("slow_hook", fun ~timeout_s:_ -> Eio.Time.sleep clock 2.0);
                ("after_budget_hook", fun ~timeout_s:_ -> ());
              ]
          in
          match outcomes with
          | [
           ("fast_hook", `Completed _);
           ("failing_hook", `Failed _);
           ("slow_hook", `Timed_out);
           ("after_budget_hook", `Timed_out);
          ] ->
              ()
          | _ -> Alcotest.fail "Unexpected drain hook outcomes"));
  (* Repeated open/close cycles do not leak pipe FDs *)
  for _ = 1 to 10 do
    Eio.Switch.run (fun sw ->
        Camavel.Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:false
          ~drain_timeout_s:0.05 (fun sd ->
            Camavel.Shutdown.trigger sd;
            Eio.Promise.await (Camavel.Shutdown.stop_promise sd);
            Alcotest.(check bool)
              "manual trigger reason" true
              (Camavel.Shutdown.reason sd = Camavel.Shutdown.Manual)))
  done

let test_uuid_v7_and_config_test_client_hardening () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.123;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let id1 = Camavel.Uuid_v7.generate_string ~clock () in
  Alcotest.(check int) "UUIDv7 length 36" 36 (String.length id1);
  Alcotest.(check char) "UUIDv7 version nibble 7" '7' id1.[14];
  Alcotest.(check bool)
    "UUIDv7 variant nibble in 8/9/a/b" true
    (match id1.[19] with '8' | '9' | 'a' | 'b' -> true | _ -> false);
  Eio_mock.Clock.set_time mock_clock 1_700_000_001.500;
  let id2 = Camavel.Uuid_v7.generate_string ~clock () in
  Alcotest.(check bool)
    "UUIDv7 sorts monotonically across millisecond ticks" true
    (String.compare id1 id2 < 0);
  (* 10,000 IDs at an identical frozen timestamp are all distinct *)
  let seen = Hashtbl.create 10_000 in
  for _ = 1 to 10_000 do
    let u = Camavel.Uuid_v7.generate_string ~clock () in
    if Hashtbl.mem seen u then
      Alcotest.fail ("Duplicate UUIDv7 generated at frozen timestamp: " ^ u);
    Hashtbl.add seen u ()
  done;

  (* Config.make_test and Config.pp include storage/mail fields while redacting secrets *)
  let cfg =
    Camavel.Config.make_test ~app_url:"https://app.example.test"
      ~storage_local_root:"custom/storage"
      ~mail_capture_dir:"custom/mail-capture"
      ~mail_from_address:"team@example.test" ~mail_from_name:"Acme Team" ()
  in
  let rendered = Format.asprintf "%a" Camavel.Config.pp cfg in
  Alcotest.(check bool)
    "Config.pp includes storage_local_root" true
    (contains_substring ~sub:"custom/storage" rendered);
  Alcotest.(check bool)
    "Config.pp includes mail_capture_dir" true
    (contains_substring ~sub:"custom/mail-capture" rendered);
  Alcotest.(check bool)
    "Config.pp includes mail_from_address" true
    (contains_substring ~sub:"team@example.test" rendered);
  Alcotest.(check bool)
    "Config.pp redacts app_key" false
    (contains_substring ~sub:"0123456789abcdef0123456789abcdef" rendered);

  (* Test_client decodes percent-encoded XSRF-TOKEN cookies and strips CR/LF in multipart content_type *)
  let seen_xsrf = ref None in
  let echo_handler req =
    match Camavel_http.Request.path req with
    | "/seed" ->
        Camavel_http.Response.empty Camavel_http.Status.ok
        |> Camavel_http.Response.add_set_cookie "XSRF-TOKEN=tok%2B1%2F2; Path=/"
    | _ ->
        seen_xsrf := Camavel_http.Request.header req "X-XSRF-Token";
        Camavel_http.Response.empty Camavel_http.Status.ok
  in
  let client = Camavel_test.Test_client.make ~sw echo_handler in
  ignore (Camavel_test.Test_client.get client "/seed");
  ignore (Camavel_test.Test_client.post_json client "/submit" (`Assoc []));
  Alcotest.(check (option string))
    "Test_client sends URL-decoded X-XSRF-Token header" (Some "tok+1/2")
    !seen_xsrf;
  let _ct, mp_body =
    Camavel_test.Test_client.encode_multipart
      [
        Camavel_test.Test_client.File_part
          {
            name = "file";
            filename = "doc.txt";
            content_type = Some "text/plain\r\nX-Injected: evil";
            content = "hello";
          };
      ]
  in
  Alcotest.(check bool)
    "encode_multipart strips CR/LF from content_type" false
    (contains_substring ~sub:"\r\nX-Injected" mp_body)

let test_storage_driver_and_presign () =
  Eio_main.run @@ fun stdenv ->
  let fs = Eio.Stdenv.fs stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  let tmp_root =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_storage_drv_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100000))
  in
  let tmp_dir = Eio.Path.(fs / tmp_root) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;
  Fun.protect
    ~finally:(fun () ->
      try Eio.Path.rmtree ~missing_ok:true tmp_dir with _ -> ())
    (fun () ->
      let local =
        Camavel.Storage.Local.make ~fs:tmp_dir ~clock ~root:"uploads"
      in
      (match
         Camavel.Storage.Driver.presign local ~key:"docs/readme.txt"
           ~http_method:`GET ~expires_in_s:300 ()
       with
      | Error (`Unsupported_by_driver "local") -> ()
      | Error err ->
          Alcotest.fail
            (Format.asprintf "Expected Unsupported_by_driver local, got %a"
               Camavel.Storage.pp_presign_error err)
      | Ok _ -> Alcotest.fail "Expected presign error on Storage.Local");
      let fake = Camavel.Storage.Fake.make ~clock () in
      let fake_svc = Camavel.Storage.Fake.service fake in
      (match
         Camavel.Storage.Driver.presign fake_svc ~key:"docs/readme.txt"
           ~http_method:`GET ~expires_in_s:300 ()
       with
      | Error (`Unsupported_by_driver "fake") -> ()
      | _ -> Alcotest.fail "Expected Unsupported_by_driver fake");
      let called_key = ref None in
      let custom_svc =
        Camavel.Storage.Driver.make ~driver_name:"custom_s3"
          ~put:(fun ~key ~content_type data ->
            called_key := Some key;
            fake_svc.put ~key ~content_type data)
          ~put_stream:(fun ~key ~content_type ?max_bytes src ->
            fake_svc.put_stream ~key ~content_type ?max_bytes src)
          ~get:(fun ~key -> fake_svc.get ~key)
          ~with_stream:(fun ~key fn -> fake_svc.with_stream ~key fn)
          ~exists:(fun ~key -> fake_svc.exists ~key)
          ~delete:(fun ~key -> fake_svc.delete ~key)
          ~presign:(fun ~key ~http_method ~expires_in_s ?content_type () ->
            if expires_in_s < 1 || expires_in_s > 604_800 then
              Error (`Invalid_presign_ttl expires_in_s)
            else
              let required_headers =
                match content_type with
                | Some ct -> [ ("Host", "bucket.test"); ("Content-Type", ct) ]
                | None -> [ ("Host", "bucket.test") ]
              in
              Ok
                {
                  Camavel.Storage.url = "https://bucket.test/" ^ key;
                  http_method;
                  expires_at_s = 1000.0 +. float_of_int expires_in_s;
                  required_headers;
                })
          ()
      in
      (match
         custom_svc.put ~key:"../escape.txt" ~content_type:"text/plain" "bad"
       with
      | Error (`Invalid_key _) -> ()
      | _ -> Alcotest.fail "Driver.make should validate keys before put");
      Alcotest.(check (option string))
        "put callback not invoked for invalid key" None !called_key;
      (match
         Camavel.Storage.Driver.presign custom_svc ~key:"../escape.txt"
           ~http_method:`GET ~expires_in_s:60 ()
       with
      | Error (`Invalid_key _) -> ()
      | _ -> Alcotest.fail "Driver.presign should validate keys");
      let presigned =
        Result.get_ok
          (Camavel.Storage.Driver.presign custom_svc ~key:"reports/q4.pdf"
             ~http_method:`PUT ~expires_in_s:900 ~content_type:"application/pdf"
             ())
      in
      Alcotest.(check string)
        "presigned url" "https://bucket.test/reports/q4.pdf" presigned.url;
      Alcotest.(check bool)
        "required Content-Type header present" true
        (List.assoc_opt "Content-Type" presigned.required_headers
        = Some "application/pdf"))

let with_storage_temp_dir fn =
  let tmp_root =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_storage_local_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1000.0) land 0xFFFFFF))
  in
  let rec rm_rf p =
    if Sys.file_exists p then
      if Sys.is_directory p then (
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        try Unix.rmdir p with _ -> ())
      else try Unix.unlink p with _ -> ()
  in
  rm_rf tmp_root;
  Unix.mkdir tmp_root 0o700;
  Fun.protect ~finally:(fun () -> rm_rf tmp_root) (fun () -> fn tmp_root)

let test_storage_local_and_fake () =
  Eio_main.run @@ fun stdenv ->
  let fs = Eio.Stdenv.fs stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  with_storage_temp_dir @@ fun tmp_root ->
  let tmp_dir = Eio.Path.(fs / tmp_root) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;

  (* Key validation matrix. *)
  let invalid_keys =
    [
      "";
      String.make 513 'a';
      "a\000b";
      "a\\b";
      "a\001b";
      "/absolute";
      "trailing/";
      "empty//segment";
      "dot/./segment";
      "dot/../segment";
      "hidden/.file";
      "spaces in/segment";
      "nine/a/b/c/d/e/f/g/h";
      "short/" ^ String.make 121 'x';
    ]
  in
  List.iter
    (fun key ->
      match Camavel.Storage.Key.of_string key with
      | Ok _ -> Alcotest.fail ("Key.of_string accepted invalid key: " ^ key)
      | Error (`Invalid_key _) -> ())
    invalid_keys;
  List.iter
    (fun key ->
      match Camavel.Storage.Key.of_string key with
      | Ok k ->
          Alcotest.(check string)
            ("key roundtrip " ^ key) key
            (Camavel.Storage.Key.to_string k)
      | Error (`Invalid_key msg) ->
          Alcotest.fail ("Key.of_string rejected valid key: " ^ msg))
    [ "a"; "docs/readme.txt"; "a/b/c_d-e.f" ];
  let key_a = Result.get_ok (Camavel.Storage.Key.of_string "docs/a.txt") in
  let key_b = Result.get_ok (Camavel.Storage.Key.of_string "docs/b.txt") in
  Alcotest.(check bool)
    "Key.equal true" true
    (Camavel.Storage.Key.equal key_a
       (Result.get_ok (Camavel.Storage.Key.of_string "docs/a.txt")));
  Alcotest.(check bool)
    "Key.equal false" false
    (Camavel.Storage.Key.equal key_a key_b);
  Alcotest.(check int)
    "Key.compare ordering" (-1)
    (Camavel.Storage.Key.compare key_a key_b);
  Alcotest.(check string)
    "Key.pp" "docs/a.txt"
    (Format.asprintf "%a" Camavel.Storage.Key.pp key_a);
  (match Camavel.Storage.Key.generate ~namespace:"attachments/4f" () with
  | generated ->
      Alcotest.(check bool)
        "Key.generate namespace prefix" true
        (String.starts_with ~prefix:"attachments/4f/"
           (Camavel.Storage.Key.to_string generated)));
  (try
     ignore (Camavel.Storage.Key.generate ~namespace:"../escape" ());
     Alcotest.fail "Key.generate accepted invalid namespace"
   with Invalid_argument _ -> ());

  (* Local backend CRUD, metadata, and streaming. *)
  let local = Camavel.Storage.Local.make ~fs:tmp_dir ~clock ~root:"store" in
  Alcotest.(check bool)
    "local put creates object" true
    (match local.put ~key:"docs/a.txt" ~content_type:"text/plain" "hello" with
    | Ok meta ->
        meta.key = "docs/a.txt" && meta.size_bytes = 5L
        && meta.content_type = "text/plain"
        && String.length meta.sha256_hex = 64
    | Error _ -> false);
  let key = "docs/shared" in
  let peer = Camavel.Storage.Local.make ~fs:tmp_dir ~clock ~root:"store" in
  let write store body =
    ignore
      (Result.get_ok
         (store.Camavel.Storage.put ~key ~content_type:("text/" ^ body) body))
  in
  write local "first";
  let consistent = ref true in
  Eio.Fiber.both
    (fun () ->
      for i = 1 to 60 do
        write peer (string_of_int i)
      done)
    (fun () ->
      for _ = 1 to 90 do
        let body, meta =
          Result.get_ok
            (local.with_stream ~key (fun src meta ->
                 let b = Buffer.create 16 in
                 Eio.Flow.copy src (Eio.Flow.buffer_sink b);
                 (Buffer.contents b, meta)))
        in
        if
          meta.content_type <> "text/" ^ body
          || meta.sha256_hex <> Digestif.SHA256.(digest_string body |> to_hex)
        then consistent := false
      done);
  Alcotest.(check bool)
    "stream metadata always matches the opened file" true !consistent;
  ignore (local.delete ~key);
  (* A copied or restored file has a new inode and modification time. *)
  let copy = Eio.Path.(tmp_dir / "store" / "docs" / "copy") in
  Eio.Path.save ~create:(`Exclusive 0o600) copy "hello";
  Eio.Path.rename copy Eio.Path.(tmp_dir / "store" / "docs" / "a.txt");
  Alcotest.(check string)
    "a restored file keeps its content type" "text/plain"
    (snd (Result.get_ok (local.get ~key:"docs/a.txt"))).content_type;
  (match local.exists ~key:"docs/a.txt" with
  | Ok true -> ()
  | _ -> Alcotest.fail "local exists true expected");
  (match local.exists ~key:"docs/missing.txt" with
  | Ok false -> ()
  | _ -> Alcotest.fail "local exists false expected");
  (match local.get ~key:"docs/a.txt" with
  | Ok (data, meta) ->
      Alcotest.(check string) "local get body" "hello" data;
      Alcotest.(check string) "local get meta key" "docs/a.txt" meta.key
  | Error _ -> Alcotest.fail "local get failed");
  (match
     local.with_stream ~key:"docs/a.txt" (fun src _meta ->
         let buf = Buffer.create 8 in
         let chunk = Cstruct.create 4 in
         let rec read () =
           match Eio.Flow.single_read src chunk with
           | n ->
               Buffer.add_string buf (Cstruct.to_string ~len:n chunk);
               read ()
           | exception End_of_file -> ()
         in
         read ();
         Buffer.contents buf)
   with
  | Ok body -> Alcotest.(check string) "local with_stream body" "hello" body
  | Error _ -> Alcotest.fail "local with_stream failed");
  (match
     local.put_stream ~key:"docs/stream.txt" ~content_type:"text/plain"
       ~max_bytes:16L
       (Eio.Flow.string_source "streamed" :> Eio.Flow.source_ty Eio.Resource.t)
   with
  | Ok meta ->
      Alcotest.(check bool) "put_stream size" true (meta.size_bytes = 8L)
  | Error _ -> Alcotest.fail "local put_stream failed");
  (match
     local.put_stream ~key:"docs/too-big.txt" ~content_type:"text/plain"
       ~max_bytes:3L
       (Eio.Flow.string_source "four" :> Eio.Flow.source_ty Eio.Resource.t)
   with
  | Error (`Quota_exceeded 3L) -> ()
  | _ -> Alcotest.fail "local put_stream quota not enforced");
  (match local.get ~key:"docs/missing.txt" with
  | Error (`Not_found "docs/missing.txt") -> ()
  | _ -> Alcotest.fail "local get missing expected Not_found");
  (match local.put ~key:"../escape.txt" ~content_type:"text/plain" "bad" with
  | Error (`Invalid_key _) -> ()
  | _ -> Alcotest.fail "local put accepted invalid key");
  (match local.delete ~key:"docs/a.txt" with
  | Ok () -> ()
  | Error _ -> Alcotest.fail "local delete failed");
  (match local.delete ~key:"docs/a.txt" with
  | Ok () -> ()
  | Error _ -> Alcotest.fail "local delete should be idempotent");
  (match local.exists ~key:"docs/a.txt" with
  | Ok false -> ()
  | _ -> Alcotest.fail "local object should be gone");

  (* Metadata fallback when the sidecar is absent. *)
  (match
     local.put ~key:"docs/fallback.txt" ~content_type:"text/plain" "meta"
   with
  | Error _ -> Alcotest.fail "local put for fallback failed"
  | Ok meta ->
      let hash = Digestif.SHA256.(digest_string meta.key |> to_hex) in
      let meta_path =
        Filename.concat tmp_root
          (Filename.concat "store/.camavel_meta" (hash ^ ".json"))
      in
      if Sys.file_exists meta_path then Unix.unlink meta_path);
  (match local.get ~key:"docs/fallback.txt" with
  | Ok (_, meta) ->
      Alcotest.(check string)
        "fallback content type" "application/octet-stream" meta.content_type
  | Error _ -> Alcotest.fail "local fallback get failed");

  (* Symlink rejection inside the storage root. *)
  let outside = Filename.concat tmp_root "outside.txt" in
  Out_channel.with_open_bin outside (fun oc -> output_string oc "outside");
  let link_path =
    Filename.concat tmp_root (Filename.concat "store" "link.txt")
  in
  Unix.symlink outside link_path;
  (match local.get ~key:"link.txt" with
  | Error (`Io_error msg) ->
      Alcotest.(check bool)
        "symlink rejection message" true
        (contains_substring ~sub:"Symlink rejected" msg)
  | _ -> Alcotest.fail "local get followed a symlink");

  (* Staging directory and stale temp sweeping. *)
  let staging =
    Result.get_ok (Camavel.Storage.staging_dir local ~fallback_fs:tmp_dir)
  in
  Alcotest.(check bool)
    "local staging dir under .tmp" true
    (String.ends_with ~suffix:"store/.tmp"
       (Option.get (Eio.Path.native staging)));
  let stale =
    Filename.concat tmp_root (Filename.concat "store/.tmp" "old.part")
  in
  let fresh =
    Filename.concat tmp_root (Filename.concat "store/.tmp" "new.part")
  in
  Out_channel.with_open_bin stale (fun oc -> output_string oc "old");
  Out_channel.with_open_bin fresh (fun oc -> output_string oc "new");
  let old_time = Unix.gettimeofday () -. 7200.0 in
  Unix.utimes stale old_time old_time;
  (match
     Camavel.Storage.Local.sweep_stale_tmp ~fs:tmp_dir ~clock ~root:"store"
       ~max_age_s:3600.0 ()
   with
  | Ok 1 -> ()
  | Ok n -> Alcotest.fail (Printf.sprintf "expected 1 swept file, got %d" n)
  | Error _ -> Alcotest.fail "sweep_stale_tmp failed");
  Alcotest.(check bool) "stale part removed" false (Sys.file_exists stale);
  Alcotest.(check bool) "fresh part kept" true (Sys.file_exists fresh);

  (* Fake backend and injected faults. *)
  let fake = Camavel.Storage.Fake.make ~clock () in
  let fake_svc = Camavel.Storage.Fake.service fake in
  (match fake_svc.put ~key:"fake/a.txt" ~content_type:"text/plain" "a" with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "fake put failed");
  (match fake_svc.put ~key:"fake/b.txt" ~content_type:"text/plain" "b" with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "fake put b failed");
  Alcotest.(check (list string))
    "fake keys sorted"
    [ "fake/a.txt"; "fake/b.txt" ]
    (Camavel.Storage.Fake.keys fake);
  Alcotest.(check bool)
    "fake inspect" true
    (Camavel.Storage.Fake.inspect fake ~key:"fake/a.txt" <> None);
  (match
     fake_svc.with_stream ~key:"fake/a.txt" (fun src _meta ->
         let buf = Buffer.create 4 in
         let chunk = Cstruct.create 4 in
         (try
            while true do
              let n = Eio.Flow.single_read src chunk in
              Buffer.add_string buf (Cstruct.to_string ~len:n chunk)
            done
          with End_of_file -> ());
         Buffer.contents buf)
   with
  | Ok "a" -> ()
  | _ -> Alcotest.fail "fake with_stream failed");
  ignore (fake_svc.delete ~key:"fake/a.txt");
  Alcotest.(check (list string))
    "fake delete log" [ "fake/a.txt" ]
    (Camavel.Storage.Fake.delete_calls fake);

  Camavel.Storage.Fake.fail_next_on fake `Get (`Io_error "injected get failure");
  (match fake_svc.get ~key:"fake/b.txt" with
  | Error (`Io_error "injected get failure") -> ()
  | _ -> Alcotest.fail "fake injected get fault not raised");
  Camavel.Storage.Fake.fail_next_on fake `Exists (`Io_error "injected exists");
  (match fake_svc.exists ~key:"fake/b.txt" with
  | Error (`Io_error "injected exists") -> ()
  | _ -> Alcotest.fail "fake injected exists fault not raised");
  Camavel.Storage.Fake.fail_next_on fake `Delete (`Io_error "injected delete");
  (match fake_svc.delete ~key:"fake/b.txt" with
  | Error (`Io_error "injected delete") -> ()
  | _ -> Alcotest.fail "fake injected delete fault not raised");
  Camavel.Storage.Fake.fail_next fake (`Io_error "injected next");
  (match fake_svc.put ~key:"fake/c.txt" ~content_type:"text/plain" "c" with
  | Error (`Io_error "injected next") -> ()
  | _ -> Alcotest.fail "fake injected next fault not raised");
  Camavel.Storage.Fake.clear fake;
  Alcotest.(check (list string))
    "fake clear" []
    (Camavel.Storage.Fake.keys fake);
  Alcotest.(check (list string))
    "fake clear delete log" []
    (Camavel.Storage.Fake.delete_calls fake);

  let fake_staging =
    Result.get_ok (Camavel.Storage.staging_dir fake_svc ~fallback_fs:tmp_dir)
  in
  Alcotest.(check bool)
    "fake fallback staging dir created" true
    (Sys.file_exists (Option.get (Eio.Path.native fake_staging)));

  (* Staged upload promotion: Local zero-copy rename, fallback streaming,
     checksum mismatch cleanup, and Fake promotion. *)
  let make_staged ~path ~content =
    let promoted = ref false in
    let cleaned = ref false in
    let staged : Camavel_http.Multipart.staged_file =
      {
        field_name = "file";
        original_filename = "upload.txt";
        client_content_type = Some "text/plain";
        detected_mime = Camavel_http.Mime_sniff.Text_plain;
        mime_type = "text/plain";
        byte_size = Int64.of_int (String.length content);
        sha256_hex = Digestif.SHA256.(digest_string content |> to_hex);
        temp_path = Eio.Path.(fs / path);
        mark_promoted = (fun () -> promoted := true);
        cleanup =
          (fun () ->
            cleaned := true;
            if Sys.file_exists path then try Unix.unlink path with _ -> ());
      }
    in
    (staged, promoted, cleaned)
  in
  let rec mkdir_p path =
    if path = "" || path = "." || path = "/" || Sys.file_exists path then ()
    else (
      mkdir_p (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  mkdir_p (Filename.concat tmp_root "store/.tmp");
  let local_part = Filename.concat tmp_root "store/.tmp/local.part" in
  Out_channel.with_open_bin local_part (fun oc -> output_string oc "local-data");
  let staged_local, promoted_local, cleaned_local =
    make_staged ~path:local_part ~content:"local-data"
  in
  (match
     Camavel.Storage.store_staged local ~namespace:"uploads" staged_local
   with
  | Ok (key, meta) -> (
      Alcotest.(check bool)
        "local staged key namespace" true
        (String.starts_with ~prefix:"uploads/"
           (Camavel.Storage.Key.to_string key));
      Alcotest.(check int64) "local staged size" 10L meta.size_bytes;
      Alcotest.(check bool) "local staged mark_promoted" true !promoted_local;
      Alcotest.(check bool)
        "local staged cleanup not called" false !cleaned_local;
      Alcotest.(check bool)
        "local staged source moved" false
        (Sys.file_exists local_part);
      match local.get ~key:(Camavel.Storage.Key.to_string key) with
      | Ok (data, _) ->
          Alcotest.(check string) "local staged content" "local-data" data
      | Error _ -> Alcotest.fail "local staged object not readable")
  | Error _ -> Alcotest.fail "local store_staged failed");

  let stream_part = Filename.concat tmp_root "stream.part" in
  Out_channel.with_open_bin stream_part (fun oc -> output_string oc "streamed");
  let staged_stream, _, cleaned_stream =
    make_staged ~path:stream_part ~content:"streamed"
  in
  (match Camavel.Storage.store_staged local staged_stream with
  | Ok (key, meta) ->
      Alcotest.(check bool)
        "fallback staged cleanup called" true !cleaned_stream;
      (match local.get ~key:(Camavel.Storage.Key.to_string key) with
      | Ok (data, _) ->
          Alcotest.(check string) "fallback staged content" "streamed" data
      | Error _ -> Alcotest.fail "fallback staged object not readable");
      Alcotest.(check int64) "fallback staged meta" 8L meta.size_bytes
  | Error _ -> Alcotest.fail "local fallback store_staged failed");

  let mismatch_part = Filename.concat tmp_root "mismatch.part" in
  Out_channel.with_open_bin mismatch_part (fun oc ->
      output_string oc "mismatch");
  let staged_mismatch, _, cleaned_mismatch =
    make_staged ~path:mismatch_part ~content:"mismatch"
  in
  let staged_mismatch =
    { staged_mismatch with sha256_hex = String.make 64 '0' }
  in
  (match Camavel.Storage.store_staged local staged_mismatch with
  | Error (`Io_error msg) ->
      Alcotest.(check bool)
        "mismatch explains checksum" true
        (contains_substring ~sub:"checksum" (String.lowercase_ascii msg));
      Alcotest.(check bool) "mismatch cleanup called" true !cleaned_mismatch
  | _ -> Alcotest.fail "checksum mismatch was accepted");

  let fake_part = Filename.concat tmp_root "fake.part" in
  Out_channel.with_open_bin fake_part (fun oc -> output_string oc "fake-data");
  let staged_fake, _, cleaned_fake =
    make_staged ~path:fake_part ~content:"fake-data"
  in
  (match Camavel.Storage.store_staged fake_svc staged_fake with
  | Ok (key, meta) ->
      Alcotest.(check bool) "fake staged cleanup called" true !cleaned_fake;
      Alcotest.(check int64) "fake staged size" 9L meta.size_bytes;
      Alcotest.(check bool)
        "fake staged stored" true
        (Camavel.Storage.Fake.inspect fake
           ~key:(Camavel.Storage.Key.to_string key)
        <> None)
  | Error _ -> Alcotest.fail "fake store_staged failed");

  (* Driver.make raw key validation wrappers cover every operation. *)
  let raw_driver =
    Camavel.Storage.Driver.make ~driver_name:"raw"
      ~put:(fun ~key ~content_type:_ _ -> Error (`Io_error ("put " ^ key)))
      ~put_stream:(fun ~key ~content_type:_ ?max_bytes:_ _ ->
        Error (`Io_error ("stream " ^ key)))
      ~get:(fun ~key -> Error (`Io_error ("get " ^ key)))
      ~with_stream:(fun ~key _ -> Error (`Io_error ("with " ^ key)))
      ~exists:(fun ~key -> Error (`Io_error ("exists " ^ key)))
      ~delete:(fun ~key -> Error (`Io_error ("delete " ^ key)))
      ()
  in
  let check_invalid : 'a. (unit -> ('a, Camavel.Storage.error) result) -> unit =
   fun f ->
    match f () with
    | Error (`Invalid_key _) -> ()
    | _ -> Alcotest.fail "invalid key accepted"
  in
  List.iter
    (fun f -> f ())
    [
      (fun () ->
        check_invalid (fun () ->
            raw_driver.put ~key:"../bad" ~content_type:"x" "v"));
      (fun () -> check_invalid (fun () -> raw_driver.get ~key:"../bad"));
      (fun () ->
        check_invalid (fun () ->
            raw_driver.with_stream ~key:"../bad" (fun _ _ -> ())));
      (fun () -> check_invalid (fun () -> raw_driver.exists ~key:"../bad"));
      (fun () -> check_invalid (fun () -> raw_driver.delete ~key:"../bad"));
      (fun () ->
        check_invalid (fun () ->
            raw_driver.put_stream ~key:"../bad" ~content_type:"x"
              (Eio.Flow.string_source "v" :> Eio.Flow.source_ty Eio.Resource.t)));
    ];
  (match raw_driver.put ~key:"ok" ~content_type:"x" "v" with
  | Error (`Io_error msg) ->
      Alcotest.(check string) "raw driver put callback" "put ok" msg
  | _ -> Alcotest.fail "raw driver put callback not used");
  (* Symlinked parent directory and existing symlink are rejected. *)
  let outside_dir = Filename.concat tmp_root "outside-dir" in
  Unix.mkdir outside_dir 0o755;
  let link_dir = Filename.concat tmp_root (Filename.concat "store" "linkdir") in
  Unix.symlink outside_dir link_dir;
  (match local.put ~key:"linkdir/file.txt" ~content_type:"text/plain" "x" with
  | Error (`Io_error _) -> ()
  | _ -> Alcotest.fail "local put wrote through a symlinked parent");
  (match local.exists ~key:"link.txt" with
  | Error (`Io_error _) -> ()
  | _ -> Alcotest.fail "local exists followed a symlink");
  (match local.delete ~key:"link.txt" with
  | Error (`Io_error _) -> ()
  | _ -> Alcotest.fail "local delete followed a symlink");
  (match local.with_stream ~key:"docs/missing.txt" (fun _ _ -> ()) with
  | Error (`Not_found _) -> ()
  | _ -> Alcotest.fail "local with_stream missing expected Not_found");
  (* Corrupt metadata sidecar falls back to computed metadata. *)
  (match local.put ~key:"docs/badmeta.txt" ~content_type:"text/plain" "m" with
  | Ok meta -> (
      let hash = Digestif.SHA256.(digest_string meta.key |> to_hex) in
      let meta_path =
        Filename.concat tmp_root
          (Filename.concat "store/.camavel_meta" (hash ^ ".json"))
      in
      Out_channel.with_open_bin meta_path (fun oc -> output_string oc "{bad");
      match local.get ~key:"docs/badmeta.txt" with
      | Ok (_, fallback) ->
          Alcotest.(check string)
            "corrupt metadata fallback type" "application/octet-stream"
            fallback.content_type
      | Error _ -> Alcotest.fail "corrupt metadata get failed")
  | Error _ -> Alcotest.fail "local put badmeta failed");
  (* A non-directory storage root yields an IO error instead of raising. *)
  let not_dir = Filename.concat tmp_root "not-a-dir" in
  Out_channel.with_open_bin not_dir (fun oc -> output_string oc "x");
  let broken_root =
    Camavel.Storage.Local.make ~fs:tmp_dir ~clock ~root:"not-a-dir"
  in
  (match broken_root.get ~key:"x" with
  | Error (`Io_error _) -> ()
  | _ -> Alcotest.fail "non-directory storage root did not error");
  (match
     Camavel.Storage.Local.sweep_stale_tmp ~fs:tmp_dir ~clock
       ~root:"missing-root" ()
   with
  | Ok 0 -> ()
  | _ -> Alcotest.fail "missing staging root sweep should be zero");

  (* Fallback metadata is recomputed for streamed reads as well. *)
  (match
     local.put ~key:"docs/stream-meta.txt" ~content_type:"text/plain" "sm"
   with
  | Error _ -> Alcotest.fail "local put stream-meta failed"
  | Ok meta ->
      let hash = Digestif.SHA256.(digest_string meta.key |> to_hex) in
      let meta_path =
        Filename.concat tmp_root
          (Filename.concat "store/.camavel_meta" (hash ^ ".json"))
      in
      if Sys.file_exists meta_path then Unix.unlink meta_path);
  (match
     local.with_stream ~key:"docs/stream-meta.txt" (fun _ m -> m.content_type)
   with
  | Ok "application/octet-stream" -> ()
  | Ok other -> Alcotest.fail ("stream fallback content type was " ^ other)
  | Error _ -> Alcotest.fail "stream fallback read failed");

  (* Root fallback staging uses the process-wide private temp directory. *)
  (match
     Camavel.Storage.staging_dir fake_svc ~fallback_fs:Eio.Path.(fs / "/")
   with
  | Ok path ->
      Alcotest.(check bool)
        "root fallback staging exists" true
        (Sys.file_exists (Option.get (Eio.Path.native path)));
      Alcotest.(check int)
        "root fallback staging private" 0o700
        ((Unix.stat (Option.get (Eio.Path.native path))).Unix.st_perm land 0o777)
  | Error err ->
      Alcotest.fail
        ("root fallback staging failed: "
        ^ Format.asprintf "%a" Camavel.Storage.pp_error err));

  (* Remaining Fake fault injection points and staging permission checks. *)
  Camavel.Storage.Fake.fail_next_on fake `Put_stream
    (`Io_error "injected stream");
  (match
     fake_svc.put_stream ~key:"fake/stream.txt" ~content_type:"text/plain"
       (Eio.Flow.string_source "x" :> Eio.Flow.source_ty Eio.Resource.t)
   with
  | Error (`Io_error "injected stream") -> ()
  | _ -> Alcotest.fail "fake injected put_stream fault not raised");
  Camavel.Storage.Fake.fail_next_on fake `With_stream
    (`Io_error "injected with_stream");
  (match fake_svc.with_stream ~key:"fake/b.txt" (fun _ _ -> ()) with
  | Error (`Io_error "injected with_stream") -> ()
  | _ -> Alcotest.fail "fake injected with_stream fault not raised");
  Camavel.Storage.Fake.fail_next_on fake `Promote (`Io_error "injected promote");
  (match
     Camavel.Storage.store_staged fake_svc
       (let staged, _, _ = make_staged ~path:fake_part ~content:"fake-data" in
        staged)
   with
  | Error (`Io_error "injected promote") -> ()
  | _ -> Alcotest.fail "fake injected promote fault not raised");

  (* Staging fallback rejects a world-writable directory. *)
  let permissive = Filename.concat tmp_root "permissive-staging" in
  Unix.mkdir permissive 0o755;
  let permissive_tmp = Filename.concat permissive ".tmp" in
  Unix.mkdir permissive_tmp 0o777;
  Unix.chmod permissive_tmp 0o777;
  let fallback_fs = Eio.Path.(fs / permissive) in
  (match Camavel.Storage.staging_dir fake_svc ~fallback_fs with
  | Error (`Io_error msg) ->
      Alcotest.(check bool)
        "permissive staging rejected" true
        (contains_substring ~sub:"permissions" msg)
  | _ -> Alcotest.fail "permissive staging directory accepted");
  (match
     Camavel.Storage.Local.sweep_stale_tmp ~fs:tmp_dir ~clock ~root:"not-a-dir"
       ()
   with
  | Ok 0 -> ()
  | _ -> Alcotest.fail "sweep over a file root should be a no-op");

  (* Error pretty-printers cover all variants. *)
  List.iter
    (fun err ->
      Alcotest.(check bool)
        "storage error pretty-prints" true
        (String.length (Format.asprintf "%a" Camavel.Storage.pp_error err) > 0))
    [ `Not_found "k"; `Invalid_key "k"; `Quota_exceeded 10L; `Io_error "boom" ];
  List.iter
    (fun err ->
      Alcotest.(check bool)
        "presign error pretty-prints" true
        (String.length
           (Format.asprintf "%a" Camavel.Storage.pp_presign_error err)
        > 0))
    [ `Not_found "k"; `Invalid_presign_ttl 0; `Unsupported_by_driver "local" ]

let test_config_decode_invalid_matrix () =
  let base = [ ("APP_KEY", valid_raw_key) ] in
  let expect_issue label overrides key code =
    let source = Camavel.Config.Source.of_assoc (overrides @ base) in
    match Camavel.Config.decode source with
    | Ok _ -> Alcotest.fail (label ^ " unexpectedly decoded")
    | Error issues ->
        Alcotest.(check bool)
          (label ^ " reports " ^ key ^ "/" ^ code)
          true
          (List.exists
             (fun (i : Camavel.Config.Boot_error.issue) ->
               i.key = key && i.code = code)
             issues)
  in
  expect_issue "invalid APP_ENV"
    [ ("APP_ENV", "staging") ]
    "APP_ENV" "invalid_app_env";
  expect_issue "invalid PORT" [ ("PORT", "70000") ] "PORT" "invalid_int_range";
  expect_issue "invalid DB_CONNECTION"
    [ ("DB_CONNECTION", "oracle") ]
    "DB_CONNECTION" "invalid_dialect";
  expect_issue "invalid DATABASE_URL"
    [ ("DATABASE_URL", "postgresql://") ]
    "DATABASE_URL" "missing_postgres_host";
  expect_issue "invalid HOST"
    [ ("HOST", "not-an-ip-host") ]
    "HOST" "invalid_bind_host";
  expect_issue "invalid APP_URL scheme"
    [ ("APP_URL", "ftp://example.com") ]
    "APP_URL" "invalid_url_scheme";
  expect_issue "APP_URL userinfo"
    [ ("APP_URL", "https://user:pass@example.com") ]
    "APP_URL" "url_userinfo_forbidden";
  expect_issue "APP_URL invalid characters"
    [ ("APP_URL", "https://exa mple.com") ]
    "APP_URL" "invalid_url";
  expect_issue "empty ALLOWED_ORIGINS"
    [ ("ALLOWED_ORIGINS", " , ") ]
    "ALLOWED_ORIGINS" "empty";
  expect_issue "bad ALLOWED_ORIGINS"
    [ ("ALLOWED_ORIGINS", "https://ok.test,ftp://bad.test") ]
    "ALLOWED_ORIGINS" "invalid_url_scheme";
  expect_issue "ALLOWED_ORIGINS userinfo"
    [ ("ALLOWED_ORIGINS", "https://user:pass@ok.test") ]
    "ALLOWED_ORIGINS" "url_userinfo_forbidden";
  expect_issue "ALLOWED_ORIGINS path"
    [ ("ALLOWED_ORIGINS", "https://ok.test/path") ]
    "ALLOWED_ORIGINS" "invalid_origin";
  expect_issue "invalid cookie name"
    [ ("SESSION_COOKIE_NAME", "bad name") ]
    "SESSION_COOKIE_NAME" "invalid_cookie_name";
  expect_issue "invalid session driver"
    [ ("SESSION_DRIVER", "redis") ]
    "SESSION_DRIVER" "invalid_session_driver";
  expect_issue "zero session TTL"
    [ ("SESSION_IDLE_TTL_SECONDS", "0") ]
    "SESSION_IDLE_TTL_SECONDS" "invalid_positive_int";
  expect_issue "invalid bool"
    [ ("APP_SECURE_COOKIES", "maybe") ]
    "APP_SECURE_COOKIES" "invalid_bool";
  expect_issue "invalid mail address"
    [ ("MAIL_FROM_ADDRESS", "not-an-email") ]
    "MAIL_FROM_ADDRESS" "invalid_mail_from_address";
  expect_issue "empty mail name"
    [ ("MAIL_FROM_NAME", "") ]
    "MAIL_FROM_NAME" "empty";
  expect_issue "newline mail name"
    [ ("MAIL_FROM_NAME", "bad\rname") ]
    "MAIL_FROM_NAME" "invalid_mail_from_name";
  expect_issue "newline CSP"
    [ ("CONTENT_SECURITY_POLICY", "default-src 'self'\nscript-src *") ]
    "CONTENT_SECURITY_POLICY" "invalid_csp";
  expect_issue "invalid cache driver"
    [ ("CACHE_DRIVER", "redis") ]
    "CACHE_DRIVER" "invalid_cache_driver";
  expect_issue "empty cache prefix"
    [ ("CACHE_KEY_PREFIX", "") ]
    "CACHE_KEY_PREFIX" "empty";
  expect_issue "control cache prefix"
    [ ("CACHE_KEY_PREFIX", "bad\001prefix") ]
    "CACHE_KEY_PREFIX" "invalid_cache_key_prefix";
  expect_issue "long cache prefix"
    [ ("CACHE_KEY_PREFIX", String.make 65 'p') ]
    "CACHE_KEY_PREFIX" "invalid_cache_key_prefix";
  expect_issue "invalid rate limit driver"
    [ ("RATE_LIMIT_DRIVER", "redis") ]
    "RATE_LIMIT_DRIVER" "invalid_rate_limit_driver";
  expect_issue "invalid timezone"
    [ ("SCHEDULE_TIMEZONE", "Mars/Olympus") ]
    "SCHEDULE_TIMEZONE" "invalid_schedule_timezone";
  expect_issue "invalid log level"
    [ ("LOG_LEVEL", "loud") ]
    "LOG_LEVEL" "invalid_log_level";
  expect_issue "invalid log format"
    [ ("LOG_FORMAT", "xml") ]
    "LOG_FORMAT" "invalid_log_format";
  expect_issue "zero inbox timeout"
    [ ("READYZ_TIMEOUT_SECONDS", "0") ]
    "READYZ_TIMEOUT_SECONDS" "invalid_positive_float";
  expect_issue "negative readiness drain"
    [ ("CAMAVEL_READINESS_DRAIN_SECONDS", "-1") ]
    "CAMAVEL_READINESS_DRAIN_SECONDS" "invalid_non_negative_float";
  expect_issue "invalid inertia history"
    [ ("CAMAVEL_INERTIA_ENCRYPT_HISTORY", "maybe") ]
    "CAMAVEL_INERTIA_ENCRYPT_HISTORY" "invalid_bool";
  expect_issue "invalid inertia SSR URL"
    [ ("CAMAVEL_INERTIA_SSR_URL", "ftp://127.0.0.1/render") ]
    "CAMAVEL_INERTIA_SSR_URL" "invalid_inertia_ssr_url";
  expect_issue "invalid inertia SSR timeout"
    [ ("CAMAVEL_INERTIA_SSR_TIMEOUT_MS", "5") ]
    "CAMAVEL_INERTIA_SSR_TIMEOUT_MS" "invalid_int_range";
  expect_issue "zero DB pool size"
    [ ("DB_POOL_MAX_SIZE", "0") ]
    "DB_POOL_MAX_SIZE" "invalid_int_range";
  expect_issue "oversized DB pool"
    [ ("DB_POOL_MAX_SIZE", "257") ]
    "DB_POOL_MAX_SIZE" "invalid_int_range";
  expect_issue "zero absolute session TTL"
    [ ("SESSION_ABSOLUTE_TTL_SECONDS", "0") ]
    "SESSION_ABSOLUTE_TTL_SECONDS" "invalid_positive_int";
  expect_issue "zero remember session TTL"
    [ ("SESSION_REMEMBER_TTL_SECONDS", "0") ]
    "SESSION_REMEMBER_TTL_SECONDS" "invalid_positive_int";
  expect_issue "zero L1 cache entries"
    [ ("CACHE_L1_MAX_ENTRIES", "1") ]
    "CACHE_L1_MAX_ENTRIES" "invalid_int_range";
  expect_issue "oversized L1 cache entries"
    [ ("CACHE_L1_MAX_ENTRIES", "2000000") ]
    "CACHE_L1_MAX_ENTRIES" "invalid_int_range";
  expect_issue "zero executor domains"
    [ ("EXECUTOR_POOL_DOMAINS", "0") ]
    "EXECUTOR_POOL_DOMAINS" "invalid_int_range";
  expect_issue "oversized executor domains"
    [ ("EXECUTOR_POOL_DOMAINS", "65") ]
    "EXECUTOR_POOL_DOMAINS" "invalid_int_range";
  expect_issue "negative HSTS"
    [ ("HSTS_MAX_AGE_SECONDS", "-1") ]
    "HSTS_MAX_AGE_SECONDS" "invalid_non_negative_int";
  expect_issue "zero header timeout"
    [ ("HEADER_READ_TIMEOUT_SECONDS", "0") ]
    "HEADER_READ_TIMEOUT_SECONDS" "invalid_positive_float";
  expect_issue "zero keepalive timeout"
    [ ("IDLE_KEEPALIVE_TIMEOUT_SECONDS", "0") ]
    "IDLE_KEEPALIVE_TIMEOUT_SECONDS" "invalid_positive_float";
  expect_issue "zero max body"
    [ ("MAX_BODY_BYTES", "0") ]
    "MAX_BODY_BYTES" "invalid_positive_int";

  (* Driver/log/app-env conversion helpers accept canonical spellings. *)
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.cache_driver_of_string raw with
      | Ok d ->
          Alcotest.(check string)
            ("cache driver " ^ raw) expected
            (Camavel.Config.cache_driver_to_string d)
      | Error msg -> Alcotest.fail ("cache driver rejected: " ^ msg))
    [
      ("database", "database"); ("sql_shared", "database"); ("memory", "memory");
    ];
  (match Camavel.Config.cache_driver_of_string "redis" with
  | Error msg ->
      Alcotest.(check bool) "cache driver error" true (String.length msg > 0)
  | Ok _ -> Alcotest.fail "cache driver accepted redis");
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.rate_limit_driver_of_string raw with
      | Ok d ->
          Alcotest.(check string)
            ("rate limit driver " ^ raw)
            expected
            (Camavel.Config.rate_limit_driver_to_string d)
      | Error msg -> Alcotest.fail ("rate limit driver rejected: " ^ msg))
    [ ("database", "database"); ("sql", "database"); ("memory", "memory") ];
  (match Camavel.Config.rate_limit_driver_of_string "redis" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "rate limit driver accepted redis");
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.log_format_of_string raw with
      | Ok d ->
          Alcotest.(check string)
            ("log format " ^ raw) expected
            (Camavel.Config.log_format_to_string d)
      | Error msg -> Alcotest.fail ("log format rejected: " ^ msg))
    [ ("json", "json"); ("pretty", "pretty"); ("JSON", "json") ];
  (match Camavel.Config.log_format_of_string "xml" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "log format accepted xml");
  List.iter
    (fun (level, expected) ->
      Alcotest.(check string)
        ("log level " ^ expected) expected
        (Camavel.Config.log_level_to_string level);
      match Camavel.Config.log_level_of_string expected with
      | Ok parsed ->
          Alcotest.(check string)
            ("log level roundtrip " ^ expected)
            expected
            (Camavel.Config.log_level_to_string parsed)
      | Error msg -> Alcotest.fail ("log level rejected: " ^ msg))
    [
      (Logs.Debug, "debug");
      (Logs.Info, "info");
      (Logs.Warning, "warning");
      (Logs.Error, "error");
    ];
  (match Camavel.Config.log_level_of_string "loud" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "log level accepted loud");
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.App_env.of_string raw with
      | Ok env ->
          Alcotest.(check string)
            ("app env " ^ raw) expected
            (Camavel.Config.App_env.to_string env)
      | Error msg -> Alcotest.fail ("app env rejected: " ^ msg))
    [
      ("development", "development");
      ("dev", "development");
      ("test", "test");
      ("production", "production");
      ("prod", "production");
    ];
  (match Camavel.Config.App_env.of_string "staging" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "app env accepted staging");
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.App_env.of_string raw with
      | Ok env ->
          Alcotest.(check string)
            ("app env alias " ^ raw) expected
            (Camavel.Config.App_env.to_string env)
      | Error _ -> Alcotest.fail ("app env alias rejected: " ^ raw))
    [ ("local", "development"); ("testing", "test"); ("prod", "production") ];
  Alcotest.(check bool)
    "app env equal automatic" true
    (Camavel.Config.App_env.equal Camavel.Config.App_env.Test
       Camavel.Config.App_env.Test);
  Alcotest.(check bool)
    "app env not equal" false
    (Camavel.Config.App_env.equal Camavel.Config.App_env.Test
       Camavel.Config.App_env.Production);
  Alcotest.(check string)
    "app env pp" "test"
    (Format.asprintf "%a" Camavel.Config.App_env.pp Camavel.Config.App_env.Test);
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.cache_driver_of_string raw with
      | Ok d ->
          Alcotest.(check string)
            ("cache alias " ^ raw) expected
            (Camavel.Config.cache_driver_to_string d)
      | Error _ -> Alcotest.fail ("cache alias rejected: " ^ raw))
    [ ("sql", "database"); ("in_memory", "memory") ];
  List.iter
    (fun (raw, expected) ->
      match Camavel.Config.rate_limit_driver_of_string raw with
      | Ok d ->
          Alcotest.(check string)
            ("rate alias " ^ raw) expected
            (Camavel.Config.rate_limit_driver_to_string d)
      | Error _ -> Alcotest.fail ("rate alias rejected: " ^ raw))
    [ ("sql", "database"); ("in_memory", "memory") ];
  Alcotest.(check string)
    "log level app" "app"
    (Camavel.Config.log_level_to_string Logs.App);
  (match Camavel.Config.log_level_of_string "warn" with
  | Ok Logs.Warning -> ()
  | _ -> Alcotest.fail "log level warn alias rejected");
  (match Camavel.Config.log_level_of_string "err" with
  | Ok Logs.Error -> ()
  | _ -> Alcotest.fail "log level err alias rejected");
  (match Camavel.Config.log_format_of_string "pretty" with
  | Ok Camavel.Config.Pretty -> ()
  | _ -> Alcotest.fail "pretty log format rejected");

  let src =
    Camavel.Config.Source.of_assoc
      [ ("A", "value"); ("EMPTY", " "); ("MISSING_EMPTY", "") ]
  in
  (match Camavel.Config.Source.require_nonempty src ~key:"A" with
  | Ok "value" -> ()
  | _ -> Alcotest.fail "require_nonempty valid failed");
  (match Camavel.Config.Source.require_nonempty src ~key:"MISSING" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "require_nonempty missing accepted");
  (match Camavel.Config.Source.require_nonempty src ~key:"EMPTY" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "require_nonempty blank accepted");
  Alcotest.(check (option string))
    "optional_nonempty blank" None
    (Camavel.Config.Source.optional_nonempty src ~key:"EMPTY");
  Alcotest.(check (option string))
    "optional_nonempty value" (Some "value")
    (Camavel.Config.Source.optional_nonempty src ~key:"A");
  let process_src =
    Camavel.Config.Source.of_process ~dotenv:[ ("D", "dotenv") ] ()
  in
  Alcotest.(check (option string))
    "of_process dotenv" (Some "dotenv")
    (Camavel.Config.Source.get process_src "D");
  let boot : Camavel.Config.Boot_error.t =
    [ { Camavel.Config.Boot_error.key = "K"; code = "c"; message = "m" } ]
  in
  let rendered = Format.asprintf "%a" Camavel.Config.Boot_error.pp boot in
  Alcotest.(check bool) "boot error pp" true (String.length rendered > 0);
  (try
     ignore (Camavel.Config.make_test ~app_key_raw:"short" ());
     Alcotest.fail "make_test accepted short app key"
   with Invalid_argument _ -> ());
  try
    ignore (Camavel.Config.make_test ~database_url:"mysql://x/y" ());
    Alcotest.fail "make_test accepted bad database url"
  with Invalid_argument _ -> ()

let test_config_optional_success_paths () =
  let app_key =
    "a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8f90"
  in
  let pairs =
    [
      ("APP_ENV", "production");
      ("APP_NAME", "Acme");
      ("APP_URL", "https://app.example.test:443/");
      ("APP_KEY", app_key);
      ("DATABASE_URL", "postgresql://u:p@db.example.test:5432/app");
      ("HOST", "127.0.0.1");
      ("PORT", "8080");
      ("DB_POOL_MAX_SIZE", "8");
      ("EXECUTOR_POOL_DOMAINS", "2");
      ("SESSION_DRIVER", "database");
      ("SESSION_COOKIE_NAME", "acme_session");
      ("SESSION_IDLE_TTL_SECONDS", "900");
      ("SESSION_ABSOLUTE_TTL_SECONDS", "3600");
      ("SESSION_REMEMBER_TTL_SECONDS", "86400");
      ("MAIL_DRIVER", "smtp");
      ("MAIL_FROM_ADDRESS", "no-reply@example.test");
      ("MAIL_FROM_NAME", "Acme Mail");
      ("ALLOWED_ORIGINS", "https://one.test:443,https://two.test");
      ("TRUSTED_PROXIES", "10.0.0.0/8,2001:db8::/32");
      ("HSTS_MAX_AGE_SECONDS", "123");
      ("CONTENT_SECURITY_POLICY", "default-src 'self'");
      ("CACHE_DRIVER", "sql_shared");
      ("CACHE_KEY_PREFIX", "acme");
      ("CACHE_L1_MAX_ENTRIES", "64");
      ("RATE_LIMIT_DRIVER", "database");
      ("LOG_LEVEL", "debug");
      ("LOG_FORMAT", "pretty");
      ("READYZ_TIMEOUT_SECONDS", "2.5");
      ("CAMAVEL_READINESS_DRAIN_SECONDS", "1.5");
      ("METRICS_BEARER_TOKEN", "metrics-token-123");
      ("CAMAVEL_INERTIA_SSR_URL", "unix:///tmp/ssr.sock");
      ("CAMAVEL_INERTIA_SSR_TIMEOUT_MS", "2000");
      ("CAMAVEL_INERTIA_ENCRYPT_HISTORY", "true");
      ("PUBLIC_DIR", "public");
      ("STORAGE_LOCAL_ROOT", "storage");
    ]
  in
  match Camavel.Config.decode (Camavel.Config.Source.of_assoc pairs) with
  | Error issues ->
      Alcotest.fail (Camavel.Config.Boot_error.to_human_string issues)
  | Ok cfg ->
      Alcotest.(check string) "optional app name" "Acme" cfg.app_name;
      Alcotest.(check string)
        "optional app url normalized" "https://app.example.test" cfg.app_url;
      Alcotest.(check int) "optional port" 8080 cfg.port;
      Alcotest.(check int) "optional pool size" 8 cfg.db_pool_max_size;
      Alcotest.(check int)
        "optional executor domains" 2 cfg.executor_pool_domains;
      Alcotest.(check string)
        "optional session cookie" "acme_session" cfg.session_cookie_name;
      Alcotest.(check int) "optional idle ttl" 900 cfg.session_idle_ttl_s;
      Alcotest.(check string)
        "optional mail from" "no-reply@example.test" cfg.mail_from_address;
      Alcotest.(check string)
        "optional mail name" "Acme Mail" cfg.mail_from_name;
      Alcotest.(check (list string))
        "optional allowed origins normalized"
        [ "https://one.test"; "https://two.test" ]
        cfg.allowed_origins;
      Alcotest.(check int) "optional hsts" 123 cfg.hsts_max_age_s;
      Alcotest.(check (option string))
        "optional csp" (Some "default-src 'self'") cfg.csp_override;
      Alcotest.(check bool)
        "optional sql cache" true
        (cfg.cache_driver = Camavel.Config.Sql_shared);
      Alcotest.(check string)
        "optional cache prefix" "acme" cfg.cache_key_prefix;
      Alcotest.(check int) "optional l1 entries" 64 cfg.cache_l1_max_entries;
      Alcotest.(check bool)
        "optional sql rate limit" true
        (cfg.rate_limit_driver = Camavel.Config.Rate_limit_sql);
      Alcotest.(check string)
        "optional log level" "debug"
        (Camavel.Config.log_level_to_string cfg.log_level);
      Alcotest.(check bool)
        "optional pretty logs" true
        (cfg.log_format = Camavel.Config.Pretty);
      Alcotest.(check (float 0.001))
        "optional readyz timeout" 2.5 cfg.readyz_timeout_s;
      Alcotest.(check (float 0.001))
        "optional readiness grace" 1.5 cfg.shutdown_readiness_grace_s;
      Alcotest.(check bool)
        "optional metrics token present" true
        (Option.is_some cfg.metrics_bearer_token);
      Alcotest.(check (option string))
        "optional SSR url" (Some "unix:///tmp/ssr.sock") cfg.inertia_ssr_url;
      Alcotest.(check int)
        "optional SSR timeout" 2000 cfg.inertia_ssr_timeout_ms;
      Alcotest.(check bool)
        "optional inertia history" true cfg.inertia_encrypt_history

let () =
  Alcotest.run "camavel_core"
    [
      ( "Secret",
        [
          Alcotest.test_case "decode, equality, and redaction" `Quick
            test_secret_decode_and_redaction;
          Alcotest.test_case "HKDF-SHA256 subkey derivation" `Quick
            test_secret_hkdf_subkeys;
        ] );
      ( "Storage_driver",
        [
          Alcotest.test_case "Storage.Driver make, validation, and presign"
            `Quick test_storage_driver_and_presign;
          Alcotest.test_case
            "Storage.Local CRUD, staging, sweep, symlinks, and Fake faults"
            `Quick test_storage_local_and_fake;
        ] );
      ( "Uuid_v7_and_config_pp",
        [
          Alcotest.test_case
            "RFC 9562 CSPRNG UUIDv7, Config.pp storage/mail, Test_client XSRF \
             & multipart"
            `Quick test_uuid_v7_and_config_test_client_hardening;
        ] );
      ( "Config_loader",
        [
          Alcotest.test_case "dotenv parsing and env overlay" `Quick
            test_dotenv_parsing_and_overlay;
          Alcotest.test_case "applicative 5-error accumulation and JSON" `Quick
            test_config_applicative_accumulation;
          Alcotest.test_case "invalid environment matrix and conversion helpers"
            `Quick test_config_decode_invalid_matrix;
          Alcotest.test_case "optional success paths" `Quick
            test_config_optional_success_paths;
          Alcotest.test_case "Eio fs load and pp redaction" `Quick
            test_config_load_from_eio_fs_and_pp_redaction;
        ] );
      ( "Prod_honesty",
        [
          Alcotest.test_case "production SQLite honesty gate and opt-in" `Quick
            test_prod_honesty_gate;
        ] );
      ( "Config_fingerprint",
        [
          Alcotest.test_case "secret invariance and non-secret sensitivity"
            `Quick test_config_fingerprint_invariance_and_sensitivity;
        ] );
      ( "Validation",
        [
          Alcotest.test_case "applicative accumulation and type unification"
            `Quick test_validation_applicative_and_unification;
          Alcotest.test_case "QCheck2 500-case Field_errors Yojson roundtrip"
            `Quick test_validation_qcheck_500;
        ] );
      ( "Services_and_env",
        [
          Alcotest.test_case
            "production requires a mail transport or explicit capture" `Quick
            test_production_requires_mail_transport;
          Alcotest.test_case
            "Env.with_live, mail, storage, cache, executor_pool" `Quick
            test_services_and_live_env;
        ] );
      ( "Shutdown_sigterm",
        [
          Alcotest.test_case "SIGTERM self-pipe wakeup and bounded drain hooks"
            `Quick test_shutdown_sigterm_and_drain;
        ] );
    ]
