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
let key_a = "0123456789abcdef0123456789abcdef"
let key_b = "fedcba9876543210fedcba9876543210"

(* ---- Database_url suite ---- *)

let test_database_url_classification_and_errors () =
  let pg =
    Result.get_ok
      (Camavel_db.Database_url.parse
         "postgresql://alice:s3cr3t!@10.0.1.15:5432/camavel_prod?sslmode=require&sslpassword=certpw")
  in
  Alcotest.(check bool)
    "pg dialect" true
    (Camavel_db.Database_url.dialect pg = Camavel_db.Dialect.Postgres);
  let pg_red = Camavel_db.Database_url.to_redacted_string pg in
  Alcotest.(check bool)
    "pg redacted hides userinfo password" false
    (contains_substring ~sub:"s3cr3t!" pg_red);
  Alcotest.(check bool)
    "pg redacted hides sslpassword" false
    (contains_substring ~sub:"certpw" pg_red);
  Alcotest.(check bool)
    "pg redacted shows <REDACTED>" true
    (contains_substring ~sub:"<REDACTED>" pg_red);
  Alcotest.(check string)
    "pg non_secret_fingerprint_input"
    "postgres://10.0.1.15:5432/camavel_prod?sslmode=require"
    (Camavel_db.Database_url.non_secret_fingerprint_input pg);
  let sq_rel =
    Result.get_ok (Camavel_db.Database_url.parse "sqlite://storage/app.sqlite3")
  in
  Alcotest.(check bool)
    "sqlite dialect" true
    (Camavel_db.Database_url.dialect sq_rel = Camavel_db.Dialect.Sqlite);
  Alcotest.(check (option string))
    "sqlite normalized to sqlite3" (Some "sqlite3")
    (Uri.scheme (Camavel_db.Database_url.expose_uri_for_driver sq_rel));
  let sq_mem =
    Result.get_ok (Camavel_db.Database_url.parse "sqlite::memory:")
  in
  Alcotest.(check string)
    "sqlite::memory: normalized" "sqlite3::memory:"
    (Uri.to_string (Camavel_db.Database_url.expose_uri_for_driver sq_mem));
  (* Malformed / unsupported / missing host errors must redact credentials *)
  let cases =
    [
      ( "mysql://root:my_secret_pw@db.local/app?token=my_tok",
        "my_secret_pw",
        "my_tok" );
      ( "postgres://u:bad_port_pw@db.local:notaport/app?pwd=q_pw",
        "bad_port_pw",
        "q_pw" );
      ("postgres://u:no_host_pw@/app?api_key=k_secret", "no_host_pw", "k_secret");
    ]
  in
  List.iter
    (fun (raw, pw, qv) ->
      match Camavel_db.Database_url.parse raw with
      | Ok _ -> Alcotest.fail ("Expected parse error for " ^ raw)
      | Error err ->
          let msg = Camavel_db.Database_url.error_to_string err in
          Alcotest.(check bool)
            "error hides password" false
            (contains_substring ~sub:pw msg);
          Alcotest.(check bool)
            "error hides query secret" false
            (contains_substring ~sub:qv msg);
          Alcotest.(check bool)
            "error contains <REDACTED>" true
            (contains_substring ~sub:"<REDACTED>" msg))
    cases;
  Alcotest.(check bool)
    "empty rejected" true
    (Camavel_db.Database_url.parse "  " = Error `Empty);
  match Camavel_db.Database_url.parse "sqlite3://" with
  | Error (`Missing_sqlite_target _) -> ()
  | _ -> Alcotest.fail "Expected Missing_sqlite_target"

let test_database_url_qcheck_500 () =
  let gen_alnum min_l max_l =
    let gen_ch =
      QCheck2.Gen.oneof_list
        [
          'a';
          'b';
          'c';
          'd';
          'e';
          'f';
          'g';
          'h';
          'k';
          'm';
          'n';
          'p';
          'q';
          'r';
          's';
          't';
          'u';
          'v';
          'w';
          'x';
          'y';
          'z';
          'A';
          'B';
          'C';
          'D';
          'X';
          'Y';
          'Z';
          '0';
          '1';
          '2';
          '3';
          '4';
          '5';
          '6';
          '7';
          '8';
          '9';
          '!';
          '_';
          '-';
        ]
    in
    QCheck2.Gen.(string_size ~gen:gen_ch (int_range min_l max_l))
  in
  let gen_sensitive_key =
    QCheck2.Gen.oneof_list
      [
        "password";
        "PASSWORD";
        "pass";
        "pwd";
        "sslpassword";
        "secret";
        "TOKEN";
        "api_key";
      ]
  in
  let gen_scheme =
    QCheck2.Gen.oneof_list [ "postgresql"; "postgres"; "mysql"; "http" ]
  in
  let gen_case =
    QCheck2.Gen.(
      quad gen_scheme (gen_alnum 8 18) (gen_alnum 8 18)
        (pair gen_sensitive_key bool))
  in
  let prop =
    QCheck2.Test.make ~count:500
      ~name:"Database_url random credential redaction" gen_case
      (fun (scheme, pw_raw, qval_raw, (skey, malformed_port)) ->
        let pw = "PW_" ^ pw_raw in
        let qval = "QV_" ^ qval_raw in
        let port = if malformed_port then "notaport" else "5432" in
        let raw =
          Printf.sprintf
            "%s://alice:%s@db.internal:%s/app?sslmode=require&%s=%s" scheme pw
            port skey qval
        in
        let scrubbed = Camavel_db.Database_url.redact_raw raw in
        let scrubbed_ok =
          (not (contains_substring ~sub:pw scrubbed))
          && (not (contains_substring ~sub:qval scrubbed))
          && contains_substring ~sub:"<REDACTED>" scrubbed
        in
        let parsed_ok =
          match Camavel_db.Database_url.parse raw with
          | Ok db_url ->
              let pp_s =
                Format.asprintf "%a" Camavel_db.Database_url.pp db_url
              in
              let fp_s =
                Camavel_db.Database_url.non_secret_fingerprint_input db_url
              in
              (not (contains_substring ~sub:pw pp_s))
              && (not (contains_substring ~sub:qval pp_s))
              && (not (contains_substring ~sub:pw fp_s))
              && (not (contains_substring ~sub:qval fp_s))
              && contains_substring ~sub:"<REDACTED>" pp_s
          | Error err ->
              let err_s = Camavel_db.Database_url.error_to_string err in
              (not (contains_substring ~sub:pw err_s))
              && (not (contains_substring ~sub:qval err_s))
              && contains_substring ~sub:"<REDACTED>" err_s
        in
        scrubbed_ok && parsed_ok)
  in
  run_qcheck "Database_url 500-case random credential redaction" prop

(* ---- Session_codec suite ---- *)

let test_session_codec_aead_and_principals () =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock 1_700_000_000.0;
  let codec1 =
    Camavel_http.Session.Codec.create ~key_material:key_a
      ~cookie_name:"camavel_session" ~ttl_s:3600 ()
  in
  Alcotest.(check string)
    "Codec.pp redacts" "<REDACTED>"
    (Format.asprintf "%a" Camavel_http.Session.Codec.pp codec1);
  let store =
    Camavel_http.Session.Store.cookie_aead ~codec:codec1 ~ttl_s:3600
      ~cookie_name:"camavel_session"
  in
  let s =
    store.load_or_create
      ~clock:(clock :> float Eio.Time.clock_ty Eio.Resource.t)
      ~cookie_value:None
  in
  let uid = Result.get_ok (Camavel_shared.Ids.User_id.of_string "usr_42") in
  let unverified : Camavel_http.Session.Principal.t =
    { user_id = uid; email = "ada@example.com"; email_verified_at = None }
  in
  Alcotest.(check bool)
    "unverified principal rejected by Verified_principal" true
    (Option.is_none
       (Camavel_http.Session.Verified_principal.of_principal unverified));
  let verified : Camavel_http.Session.Principal.t =
    {
      user_id = uid;
      email = "ada@example.com";
      email_verified_at = Some "2026-12-05T12:00:00Z";
    }
  in
  let vp =
    Option.get (Camavel_http.Session.Verified_principal.of_principal verified)
  in
  Alcotest.(check string)
    "verified_at" "2026-12-05T12:00:00Z"
    (Camavel_http.Session.Verified_principal.verified_at vp);
  Alcotest.(check bool)
    "to_principal equal" true
    (Camavel_http.Session.Principal.equal verified
       (Camavel_http.Session.Verified_principal.to_principal vp));
  Camavel_http.Session.set_principal s (Some verified);
  Camavel_http.Session.put s ~key:"theme" "dark";
  let c1 =
    Result.get_ok
      (Camavel_http.Session.Codec.encode codec1 ~now_s:1_700_000_000.0 s)
  in
  let c2 =
    Result.get_ok
      (Camavel_http.Session.Codec.encode codec1 ~now_s:1_700_000_000.0 s)
  in
  Alcotest.(check bool)
    "fresh 12-byte nonce produces distinct ciphertexts" false
    (String.equal c1 c2);
  let decoded =
    Result.get_ok
      (Camavel_http.Session.Codec.decode codec1 ~now_s:1_700_000_100.0 c1)
  in
  Alcotest.(check string)
    "id roundtrip"
    (Camavel_http.Session.id s)
    (Camavel_http.Session.id decoded);
  Alcotest.(check (option string))
    "data roundtrip" (Some "dark")
    (Camavel_http.Session.get decoded ~key:"theme");
  Alcotest.(check bool)
    "principal roundtrip" true
    (Option.equal Camavel_http.Session.Principal.equal (Some verified)
       (Camavel_http.Session.principal decoded));
  (* Cookie name adata binding rejects cross-cookie replay *)
  let codec_other_name =
    Camavel_http.Session.Codec.create ~key_material:key_a
      ~cookie_name:"other_session" ~ttl_s:3600 ()
  in
  Alcotest.(check bool)
    "wrong cookie_name adata rejected as Tampered" true
    (Camavel_http.Session.Codec.decode codec_other_name ~now_s:1_700_000_100.0
       c1
    = Error `Tampered);
  (* Key rotation via previous_keys *)
  let codec_rotated =
    Camavel_http.Session.Codec.create ~key_material:key_b
      ~previous_keys:[ key_a ] ~cookie_name:"camavel_session" ~ttl_s:3600 ()
  in
  Alcotest.(check bool)
    "previous_keys decodes prior cookie" true
    (Result.is_ok
       (Camavel_http.Session.Codec.decode codec_rotated ~now_s:1_700_000_100.0
          c1));
  let codec_b_only =
    Camavel_http.Session.Codec.create ~key_material:key_b
      ~cookie_name:"camavel_session" ~ttl_s:3600 ()
  in
  Alcotest.(check bool)
    "retired key rejected" true
    (Camavel_http.Session.Codec.decode codec_b_only ~now_s:1_700_000_100.0 c1
    = Error `Tampered);
  (* Expiry check *)
  Alcotest.(check bool)
    "expired cookie rejected" true
    (Camavel_http.Session.Codec.decode codec1 ~now_s:1_700_003_600.0 c1
    = Error `Expired);
  (* Cookie header attributes *)
  let hdr_prod =
    Camavel_http.Session.cookie_header ~cookie_name:"camavel_session"
      ~max_age_s:3600 ~secure:true c1
  in
  let hdr_dev =
    Camavel_http.Session.cookie_header ~cookie_name:"camavel_session"
      ~max_age_s:3600 ~secure:false c1
  in
  Alcotest.(check bool)
    "prod header has HttpOnly, SameSite=Lax, Secure" true
    (contains_substring ~sub:"HttpOnly" hdr_prod
    && contains_substring ~sub:"SameSite=Lax" hdr_prod
    && contains_substring ~sub:"; Secure" hdr_prod);
  Alcotest.(check bool)
    "dev header omits Secure" false
    (contains_substring ~sub:"; Secure" hdr_dev);
  (* 4,096-byte cookie ceiling *)
  Camavel_http.Session.put s ~key:"huge" (String.make 4000 'x');
  match Camavel_http.Session.Codec.encode codec1 ~now_s:1_700_000_000.0 s with
  | Error (`Cookie_too_large len) ->
      Alcotest.(check bool) "reported length > 4096" true (len > 4096)
  | Ok _ -> Alcotest.fail "Expected Cookie_too_large"

let test_session_codec_malformed_and_payload_validation () =
  let module S = Camavel_http.Session in
  let codec =
    S.Codec.create ~key_material:key_a ~cookie_name:"camavel_session"
      ~ttl_s:3600 ()
  in
  List.iter
    (fun raw ->
      let expected =
        if raw = "v1." ^ String.make 32 'A' then `Malformed else `Malformed
      in
      Alcotest.(check bool)
        ("malformed cookie rejected: " ^ raw)
        true
        (S.Codec.decode codec ~now_s:1_700_000_000.0 raw = Error expected))
    [ ""; "not-a-session"; "v2."; "v1."; "v1.!!!!"; "v1." ^ String.make 32 'A' ];
  List.iter
    (fun (label, f) ->
      match f () with
      | _ -> Alcotest.fail (label ^ " accepted")
      | exception Invalid_argument _ -> ())
    [
      ( "empty cookie name",
        fun () ->
          ignore
            (S.Codec.create ~key_material:key_a ~cookie_name:" " ~ttl_s:1 ()) );
      ( "zero ttl",
        fun () ->
          ignore
            (S.Codec.create ~key_material:key_a ~cookie_name:"c" ~ttl_s:0 ()) );
      ( "short key",
        fun () ->
          ignore
            (S.Codec.create ~key_material:"short" ~cookie_name:"c" ~ttl_s:1 ())
      );
    ];
  let default = 1_700_000_000.0 in
  (match
     S.Internal.payload_of_yojson ~default_created_at_s:default (`Assoc [])
   with
  | Ok (t, false, [], [], []) when t = default -> ()
  | _ -> Alcotest.fail "empty session payload");
  (match
     S.Internal.payload_of_yojson ~default_created_at_s:default
       (`Assoc
          [
            ("created_at_s", `Float 1.5);
            ("remember_me", `Bool true);
            ("data", `Assoc [ ("k", `String "v") ]);
            ("flash", `Assoc [ ("ok", `String "y") ]);
            ("errors", `Assoc []);
          ])
   with
  | Ok (1.5, true, [ ("k", "v") ], [ ("ok", `String "y") ], []) -> ()
  | _ -> Alcotest.fail "valid session payload");
  List.iter
    (fun (label, json) ->
      match S.Internal.payload_of_yojson ~default_created_at_s:default json with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail (label ^ " accepted"))
    [
      ("non-object", `List []);
      ("bad data", `Assoc [ ("data", `Assoc [ ("k", `Int 1) ]) ]);
      ("non-object data", `Assoc [ ("data", `String "x") ]);
      ("non-object flash", `Assoc [ ("flash", `String "x") ]);
      ("non-object errors", `Assoc [ ("errors", `String "x") ]);
      ("bad error bag", `Assoc [ ("errors", `Assoc [ ("bag", `Int 1) ]) ]);
    ]

let test_session_codec_qcheck_500_tamper () =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock 1_700_000_000.0;
  let codec =
    Camavel_http.Session.Codec.create ~key_material:key_a
      ~cookie_name:"camavel_session" ~ttl_s:7200 ()
  in
  let store =
    Camavel_http.Session.Store.cookie_aead ~codec ~ttl_s:7200
      ~cookie_name:"camavel_session"
  in
  let s =
    store.load_or_create
      ~clock:(clock :> float Eio.Time.clock_ty Eio.Resource.t)
      ~cookie_value:None
  in
  Camavel_http.Session.put s ~key:"role" "editor";
  let valid_cookie =
    Result.get_ok
      (Camavel_http.Session.Codec.encode codec ~now_s:1_700_000_000.0 s)
  in
  let len = String.length valid_cookie in
  let gen_tamper =
    QCheck2.Gen.(pair (int_range 3 (len - 1)) (int_range 1 63))
  in
  let b64_chars =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"AEAD tamper rejection (500 cases)"
      gen_tamper (fun (idx, delta) ->
        let buf = Bytes.of_string valid_cookie in
        let orig = Bytes.get buf idx in
        let pos = Option.value ~default:0 (String.index_opt b64_chars orig) in
        let replacement = b64_chars.[(pos + delta) mod 64] in
        Bytes.set buf idx replacement;
        let tampered = Bytes.unsafe_to_string buf in
        match
          Camavel_http.Session.Codec.decode codec ~now_s:1_700_000_100.0
            tampered
        with
        | Error (`Tampered | `Malformed) -> true
        | Error `Expired | Ok _ -> false)
  in
  run_qcheck "AEAD 500-case tamper rejection" prop

(* ---- Session_lifecycle suite ---- *)

let test_session_single_hop_flash_errors_and_regenerate () =
  Eio_mock.Backend.run @@ fun () ->
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock 1_700_000_000.0;
  let clock_res = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let codec =
    Camavel_http.Session.Codec.create ~key_material:key_a
      ~cookie_name:"camavel_session" ~ttl_s:7200 ()
  in
  let cookie_store =
    Camavel_http.Session.Store.cookie_aead ~codec ~ttl_s:7200
      ~cookie_name:"camavel_session"
  in
  let mem_store =
    Camavel_http.Session.Store.in_memory ~cookie_name:"camavel_session"
      ~ttl_s:7200 ()
  in
  (* Verify single-hop flash & named error bags on both cookie_aead and in_memory *)
  List.iter
    (fun (store : Camavel_http.Session.Store.t) ->
      let s1 = store.load_or_create ~clock:clock_res ~cookie_value:None in
      Camavel_http.Session.put_flash_message s1 ~level:`Success "Post saved.";
      Camavel_http.Session.put_errors s1 ~bag:"createPost"
        (Camavel_http.Field_errors.singleton "title" "Title is required");
      let tok1 = Result.get_ok (store.persist ~clock:clock_res s1) in
      (* Visit 2 reads and pops flash + errors *)
      let s2 =
        store.load_or_create ~clock:clock_res ~cookie_value:(Some tok1)
      in
      Alcotest.(check int)
        (store.backend_name ^ " peek_flash")
        1
        (List.length (Camavel_http.Session.peek_flash s2));
      let popped_flash = Camavel_http.Session.pop_flash s2 in
      Alcotest.(check bool)
        (store.backend_name ^ " popped success flash")
        true
        (List.assoc_opt "success" popped_flash = Some (`String "Post saved."));
      Alcotest.(check int)
        (store.backend_name ^ " flash cleared after pop")
        0
        (List.length (Camavel_http.Session.peek_flash s2));
      let popped_errs = Camavel_http.Session.pop_errors s2 in
      Alcotest.(check (option (list string)))
        (store.backend_name ^ " popped named error bag")
        (Some [ "Title is required" ])
        (List.assoc_opt "createPost" popped_errs
        |> Option.map (Camavel_http.Field_errors.get "title"));
      let tok2 = Result.get_ok (store.persist ~clock:clock_res s2) in
      (* Visit 3 sees empty flash and empty errors *)
      let s3 =
        store.load_or_create ~clock:clock_res ~cookie_value:(Some tok2)
      in
      Alcotest.(check int)
        (store.backend_name ^ " next visit flash empty")
        0
        (List.length (Camavel_http.Session.pop_flash s3));
      Alcotest.(check int)
        (store.backend_name ^ " next visit errors empty")
        0
        (List.length (Camavel_http.Session.pop_errors s3)))
    [ cookie_store; mem_store ];
  (* Session.regenerate rotates ID + CSRF and invalidates prior sha256_token in Store.in_memory *)
  let s = mem_store.load_or_create ~clock:clock_res ~cookie_value:None in
  let uid = Result.get_ok (Camavel_shared.Ids.User_id.of_string "usr_7") in
  let p : Camavel_http.Session.Principal.t =
    { user_id = uid; email = "u@example.com"; email_verified_at = None }
  in
  Camavel_http.Session.set_principal s (Some p);
  let old_id = Camavel_http.Session.id s in
  let old_csrf = Camavel_http.Session.csrf_secret s in
  let old_tok = Result.get_ok (mem_store.persist ~clock:clock_res s) in
  Alcotest.(check string) "in_memory persist returns raw id" old_id old_tok;
  Alcotest.(check int)
    "sha256_token is 64-char hex" 64
    (String.length (Camavel_http.Session.sha256_token old_id));
  Camavel_http.Session.regenerate s;
  let new_id = Camavel_http.Session.id s in
  let new_csrf = Camavel_http.Session.csrf_secret s in
  Alcotest.(check bool) "id rotated" false (String.equal old_id new_id);
  Alcotest.(check bool) "csrf rotated" false (String.equal old_csrf new_csrf);
  let new_tok = Result.get_ok (mem_store.persist ~clock:clock_res s) in
  (* Old token must no longer resolve to the authenticated principal *)
  let stale =
    mem_store.load_or_create ~clock:clock_res ~cookie_value:(Some old_tok)
  in
  Alcotest.(check bool)
    "old session id invalidated" true
    (Option.is_none (Camavel_http.Session.principal stale));
  (* New token resolves to the authenticated principal *)
  let live =
    mem_store.load_or_create ~clock:clock_res ~cookie_value:(Some new_tok)
  in
  Alcotest.(check bool)
    "new session id active with principal" true
    (Option.equal Camavel_http.Session.Principal.equal (Some p)
       (Camavel_http.Session.principal live));
  (* Cookie store discards tampered cookie cleanly without raising *)
  let recovered =
    cookie_store.load_or_create ~clock:clock_res
      ~cookie_value:(Some "v1.tampered_garbage")
  in
  Alcotest.(check bool)
    "tampered cookie yields fresh session" true
    (Option.is_none (Camavel_http.Session.principal recovered))

(* ---- Csrf suite ---- *)

let test_csrf_verification_and_responses () =
  Eio_mock.Backend.run @@ fun () ->
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock 1_700_000_000.0;
  let store = Camavel_http.Session.Store.in_memory () in
  let session =
    store.load_or_create
      ~clock:(clock :> float Eio.Time.clock_ty Eio.Resource.t)
      ~cookie_value:None
  in
  let tok =
    Camavel_http.Csrf.token session |> Camavel_http.Csrf.token_to_string
  in
  let allowed = [ "https://app.example.com"; "http://127.0.0.1:8000" ] in
  Alcotest.(check (option string))
    "IPv6 origin keeps brackets" (Some "https://[2001:db8::1]:8443")
    (Camavel_http.Csrf.normalize_origin "https://[2001:db8::1]:8443");
  (* Safe methods permitted without token *)
  List.iter
    (fun meth ->
      let req = Camavel_http.Request.make ~meth ~target:"/posts" () in
      Alcotest.(check bool)
        "safe method permitted" true
        (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session req = Ok ()))
    [ GET; HEAD; OPTIONS ];
  (* Cross-site Sec-Fetch-Site blocked immediately *)
  let cross_req =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:
        [
          ("Sec-Fetch-Site", "cross-site");
          ("Origin", "https://app.example.com");
          ("X-CSRF-Token", tok);
        ]
      ()
  in
  Alcotest.(check bool)
    "cross-site fetch blocked" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session cross_req
    = Error `Cross_site_fetch);
  (* Origin: null blocked *)
  let null_origin =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:[ ("Origin", "null"); ("X-CSRF-Token", tok) ]
      ()
  in
  Alcotest.(check bool)
    "Origin: null blocked" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session null_origin
    = Error (`Origin_mismatch "null"));
  (* Disallowed Origin & Referer blocked *)
  let bad_origin =
    Camavel_http.Request.make ~meth:DELETE ~target:"/posts/1"
      ~headers:[ ("Origin", "https://evil.example.net"); ("X-CSRF-Token", tok) ]
      ()
  in
  Alcotest.(check bool)
    "disallowed Origin blocked" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session bad_origin
    = Error (`Origin_mismatch "https://evil.example.net"));
  let bad_referer =
    Camavel_http.Request.make ~meth:PUT ~target:"/posts/1"
      ~headers:
        [ ("Referer", "https://evil.example.net/form"); ("X-CSRF-Token", tok) ]
      ()
  in
  Alcotest.(check bool)
    "disallowed Referer blocked" true
    (match
       Camavel_http.Csrf.verify ~allowed_origins:allowed ~session bad_referer
     with
    | Error (`Origin_mismatch _) -> true
    | _ -> false);
  (* Missing and invalid tokens rejected *)
  let missing_req =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:[ ("Origin", "https://app.example.com") ]
      ()
  in
  Alcotest.(check bool)
    "missing token rejected" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session missing_req
    = Error `Missing_token);
  let wrong_req =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:
        [ ("Origin", "https://app.example.com"); ("X-CSRF-Token", "wrong") ]
      ()
  in
  Alcotest.(check bool)
    "invalid token rejected" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session wrong_req
    = Error `Invalid_token);
  (* Valid X-CSRF-Token, URL-decoded X-XSRF-Token, and form_token accepted *)
  let ok_hdr =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:
        [
          ("Sec-Fetch-Site", "same-origin");
          ("Origin", "https://app.example.com");
          ("X-CSRF-Token", tok);
        ]
      ()
  in
  Alcotest.(check bool)
    "X-CSRF-Token accepted" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session ok_hdr = Ok ());
  let ok_xsrf =
    Camavel_http.Request.make ~meth:PATCH ~target:"/posts/1"
      ~headers:
        [
          ("Referer", "https://app.example.com/posts/1/edit");
          ("X-XSRF-Token", Uri.pct_encode tok);
        ]
      ()
  in
  Alcotest.(check bool)
    "URL-decoded X-XSRF-Token accepted" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session ok_xsrf = Ok ());
  let ok_form =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
      ()
  in
  Alcotest.(check bool)
    "form_token accepted" true
    (Camavel_http.Csrf.verify ~allowed_origins:allowed ~session ~form_token:tok
       ok_form
    = Ok ());
  (* XSRF cookie header & 419 error responses *)
  let xsrf_hdr = Camavel_http.Csrf.xsrf_cookie_header ~secure:true session in
  Alcotest.(check bool)
    "xsrf cookie header format" true
    (String.starts_with ~prefix:"XSRF-TOKEN=" xsrf_hdr
    && contains_substring ~sub:"; Secure" xsrf_hdr);
  let json_req =
    Camavel_http.Request.make ~meth:POST ~target:"/posts"
      ~headers:[ ("X-Inertia", "true") ]
      ()
  in
  let resp_json = Camavel_http.Csrf.error_response json_req `Invalid_token in
  Alcotest.(check int)
    "419 status for Inertia" 419
    (Camavel_http.Response.status resp_json);
  Alcotest.(check string)
    "419 JSON error key" "csrf_mismatch"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Camavel_http.Response.body_string resp_json)
      |> member "error" |> to_string);
  let resp_text = Camavel_http.Csrf.error_response missing_req `Missing_token in
  Alcotest.(check int)
    "419 status for text" 419
    (Camavel_http.Response.status resp_text)

(* ---- Deadline suite ---- *)

let test_deadline_timeout_and_parent_cancellation () =
  Eio_main.run @@ fun stdenv ->
  let clock =
    (Eio.Stdenv.clock stdenv :> float Eio.Time.clock_ty Eio.Resource.t)
  in
  let req_json =
    Camavel_http.Request.make ~meth:GET ~target:"/slow"
      ~headers:[ ("Accept", "application/json") ]
      ()
  in
  (* 1. Fast handler succeeds *)
  let fast_resp =
    Camavel_http.Deadline.with_deadline ~clock ~timeout_s:1.0
      (fun _ -> Camavel_http.Response.text Camavel_http.Status.ok "fast")
      req_json
  in
  Alcotest.(check int)
    "fast handler 200" 200
    (Camavel_http.Response.status fast_resp);
  (* 2. Stalled handler is cancelled, runs Fun.protect & Eio.Cancel.protect finalizers, returns 408 + Connection: close *)
  let finalizer_ran = ref false in
  let protected_ran = ref false in
  let slow_resp =
    Camavel_http.Deadline.with_deadline ~clock ~timeout_s:0.03
      (fun _ ->
        Fun.protect
          ~finally:(fun () ->
            finalizer_ran := true;
            Eio.Cancel.protect (fun () -> protected_ran := true))
          (fun () ->
            Eio.Time.sleep clock 5.0;
            Camavel_http.Response.text Camavel_http.Status.ok "unreachable"))
      req_json
  in
  Alcotest.(check bool) "Fun.protect finalizer ran" true !finalizer_ran;
  Alcotest.(check bool) "Eio.Cancel.protect cleanup ran" true !protected_ran;
  Alcotest.(check int)
    "timeout returns 408" 408
    (Camavel_http.Response.status slow_resp);
  Alcotest.(check (option string))
    "timeout sets Connection: close" (Some "close")
    (Camavel_http.Response.header slow_resp "Connection");
  Alcotest.(check string)
    "timeout JSON body" "request_timeout"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Camavel_http.Response.body_string slow_resp)
      |> member "error" |> to_string);
  (* 3. Parent switch cancellation re-raises Eio.Cancel.Cancelled rather than converting to 408 *)
  let parent_cancelled = ref false in
  let started_p, started_u = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () ->
      try
        ignore
          (Camavel_http.Deadline.with_deadline ~clock ~timeout_s:5.0
             (fun _ ->
               Eio.Promise.resolve started_u ();
               Eio.Time.sleep clock 10.0;
               Camavel_http.Response.text Camavel_http.Status.ok "never")
             req_json)
      with Eio.Cancel.Cancelled _ as exn ->
        parent_cancelled := true;
        raise exn)
    (fun () -> Eio.Promise.await started_p);
  Alcotest.(check bool)
    "parent cancellation re-raised Cancelled instead of 408" true
    !parent_cancelled

let test_session_state_helpers () =
  Eio_main.run @@ fun stdenv ->
  let clock = stdenv#clock in
  let store =
    Camavel_http.Session.Store.in_memory ~cookie_name:"camavel_session"
      ~ttl_s:7200 ()
  in
  let s = store.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "fresh session does not need persist" false
    (Camavel_http.Session.needs_persist s);
  Camavel_http.Session.put s ~key:"theme" "dark";
  Alcotest.(check bool)
    "put needs persist" true
    (Camavel_http.Session.needs_persist s);
  Alcotest.(check (option string))
    "session get" (Some "dark")
    (Camavel_http.Session.get s ~key:"theme");
  Camavel_http.Session.remove s ~key:"theme";
  Alcotest.(check (option string))
    "session remove" None
    (Camavel_http.Session.get s ~key:"theme");
  Camavel_http.Session.put s ~key:"name" "Ada";
  Camavel_http.Session.clear s;
  Alcotest.(check (option string))
    "session clear data" None
    (Camavel_http.Session.get s ~key:"name");
  Alcotest.(check bool)
    "session clear principal" true
    (Camavel_http.Session.principal s = None);
  Camavel_http.Session.put_flash s ~key:"success" (`String "ok");
  Alcotest.(check bool)
    "peek flash keeps entry" true
    (Camavel_http.Session.peek_flash s <> []);
  Camavel_http.Session.clear s;
  Alcotest.(check int)
    "pop flash empty" 0
    (List.length (Camavel_http.Session.pop_flash s));
  Camavel_http.Session.set_remember_me s true;
  Alcotest.(check bool)
    "remember me set" true
    (Camavel_http.Session.remember_me s);
  Camavel_http.Session.touch s;
  Alcotest.(check bool)
    "touch needs persist" true
    (Camavel_http.Session.needs_persist s);
  let clear_header =
    Camavel_http.Session.clear_cookie_header ~cookie_name:"camavel_session"
      ~secure:true
  in
  List.iter
    (fun needle ->
      Alcotest.(check bool)
        ("clear cookie header contains " ^ needle)
        true
        (contains_substring ~sub:needle clear_header))
    [ "Max-Age=0"; "Secure"; "HttpOnly"; "SameSite=Lax" ];
  Alcotest.(check string)
    "flash level error key" "error"
    (Camavel_http.Session.Flash.key_of_level `Error);
  Alcotest.(check string)
    "flash level info key" "info"
    (Camavel_http.Session.Flash.key_of_level `Info)

let () =
  Alcotest.run "camavel_http_session_csrf"
    [
      ( "Database_url",
        [
          Alcotest.test_case
            "classification, normalization, and error redaction" `Quick
            test_database_url_classification_and_errors;
          Alcotest.test_case "QCheck2 500-case random credential redaction"
            `Quick test_database_url_qcheck_500;
        ] );
      ( "Session_codec",
        [
          Alcotest.test_case "AEAD roundtrip, rotation, 4096 cap, principals"
            `Quick test_session_codec_aead_and_principals;
          Alcotest.test_case "QCheck2 500-case tamper rejection" `Quick
            test_session_codec_qcheck_500_tamper;
          Alcotest.test_case "malformed cookies and payload validation" `Quick
            test_session_codec_malformed_and_payload_validation;
        ] );
      ( "Session_lifecycle",
        [
          Alcotest.test_case "single-hop flash, error bags, and regenerate"
            `Quick test_session_single_hop_flash_errors_and_regenerate;
          Alcotest.test_case "state helpers, clear cookie, and flash levels"
            `Quick test_session_state_helpers;
        ] );
      ( "Csrf",
        [
          Alcotest.test_case "safe methods, Origin/Sec-Fetch-Site, eqaf, 419"
            `Quick test_csrf_verification_and_responses;
        ] );
      ( "Deadline",
        [
          Alcotest.test_case "408 timeout, finalizers, and parent cancellation"
            `Quick test_deadline_timeout_and_parent_cancellation;
        ] );
    ]
