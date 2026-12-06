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

let test_services_and_live_env () =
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
            ];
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
            "Env.with_live, mail, storage, cache, executor_pool" `Quick
            test_services_and_live_env;
        ] );
      ( "Shutdown_sigterm",
        [
          Alcotest.test_case "SIGTERM self-pipe wakeup and bounded drain hooks"
            `Quick test_shutdown_sigterm_and_drain;
        ] );
    ]
