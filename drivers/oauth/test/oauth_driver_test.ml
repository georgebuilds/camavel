(* MIT License. Offline Eio mock + dual-dialect SQLite/PostgreSQL tests for camavel_driver_oauth. *)

open Camavel_driver_oauth

let contains_sub ~haystack ~needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 || nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

(* ------------------------------------------------------------------ *)
(* Suite 1: Pkce_and_jwks                                              *)
(* ------------------------------------------------------------------ *)

let test_pkce_and_jwks () =
  (* RFC 7636 Appendix B test vector *)
  let rfc_verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk" in
  let rfc_expected = "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM" in
  Alcotest.(check string)
    "RFC 7636 S256 vector" rfc_expected
    (Pkce.compute_s256_challenge rfc_verifier);
  let pair = Pkce.generate () in
  Alcotest.(check string) "method S256" "S256" pair.challenge_method;
  Alcotest.(check int)
    "43-char verifier" 43
    (String.length (Camavel.Secret.expose_for_crypto pair.code_verifier));
  Alcotest.(check string)
    "challenge matches verifier"
    (Pkce.compute_s256_challenge
       (Camavel.Secret.expose_for_crypto pair.code_verifier))
    pair.code_challenge;
  Alcotest.(check bool)
    "constant_time_equal true" true
    (Pkce.constant_time_equal "abc123" "abc123");
  Alcotest.(check bool)
    "constant_time_equal false" false
    (Pkce.constant_time_equal "abc123" "abc124");

  (* RS256, ES256, EdDSA signing and verification + key rotation *)
  let kb1 = Oauth_mock_server.generate_keys ~suffix:"k1" () in
  let kb2 = Oauth_mock_server.generate_keys ~suffix:"k2" () in
  let jwks =
    Result.get_ok
      (Jwk_verify.parse_jwks_json
         (Oauth_mock_server.jwks_json_of_keys [ kb1; kb2 ]))
  in
  let now_s = 1_700_000_000.0 in
  let base_claims =
    `Assoc
      [
        ("iss", `String "https://idp.camavel.test");
        ("sub", `String "sub-42");
        ("aud", `String "client-abc");
        ("exp", `Float (now_s +. 600.0));
        ("iat", `Float now_s);
        ("nonce", `String "nonce-xyz");
        ("email", `String "alice@camavel.test");
        ("email_verified", `Bool true);
      ]
  in
  let check_valid label tok =
    match
      Jwk_verify.verify_id_token ~jwks
        ~expected_issuer:"https://idp.camavel.test"
        ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s tok
    with
    | Ok c ->
        Alcotest.(check string) (label ^ " sub") "sub-42" c.sub;
        Alcotest.(check bool) (label ^ " email_verified") true c.email_verified
    | Error err ->
        Alcotest.fail
          (Format.asprintf "%s failed: %a" label Jwk_verify.pp_verify_error err)
  in
  let rs_tok =
    Oauth_mock_server.sign_rs256 ~key:kb1.rsa_priv ~kid:kb1.rsa_kid base_claims
  in
  let es_tok =
    Oauth_mock_server.sign_es256 ~key:kb1.ec_priv ~kid:kb1.ec_kid base_claims
  in
  let ed_tok =
    Oauth_mock_server.sign_eddsa ~key:kb2.ed_priv ~kid:kb2.ed_kid base_claims
  in
  let es384_tok =
    Oauth_mock_server.sign_es384 ~key:kb1.p384_priv ~kid:kb1.p384_kid
      base_claims
  in
  check_valid "ES384" es384_tok;
  check_valid "RS256" rs_tok;
  check_valid "ES256" es_tok;
  check_valid "EdDSA rotated kid" ed_tok;

  (* JWK with unsupported alg (e.g. PS256) or non-sig use must be skipped rather
     than degrading to wildcard alg = None and verifying RS256 tokens. *)
  let rsa_pub = Mirage_crypto_pk.Rsa.pub_of_priv kb1.rsa_priv in
  let jwk_with_fields extra =
    let n_b64 =
      Base64.encode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
        (Z.to_bits rsa_pub.n |> String.to_seq |> List.of_seq |> List.rev
       |> List.to_seq |> String.of_seq)
    in
    let e_b64 =
      Base64.encode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
        "\x01\x00\x01"
    in
    `Assoc
      ([
         ("kty", `String "RSA");
         ("kid", `String kb1.rsa_kid);
         ("n", `String n_b64);
         ("e", `String e_b64);
       ]
      @ extra)
  in
  let unsupported_alg_jwks =
    Result.get_ok
      (Jwk_verify.parse_jwks_json
         (`Assoc
            [ ("keys", `List [ jwk_with_fields [ ("alg", `String "PS256") ] ]) ]))
  in
  Alcotest.(check int)
    "unsupported alg JWK skipped" 0
    (List.length unsupported_alg_jwks);
  (match
     Jwk_verify.verify_id_token ~jwks:unsupported_alg_jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s rs_tok
   with
  | Error (Jwk_verify.Unknown_kid _) -> ()
  | _ -> Alcotest.fail "expected PS256 JWK to be rejected for RS256 token");
  let non_sig_use_jwks =
    Result.get_ok
      (Jwk_verify.parse_jwks_json
         (`Assoc
            [
              ( "keys",
                `List
                  [
                    jwk_with_fields
                      [ ("use", `String "other"); ("alg", `String "RS256") ];
                  ] );
            ]))
  in
  Alcotest.(check int)
    "non-sig use JWK skipped" 0
    (List.length non_sig_use_jwks);
  let non_string_meta_jwks =
    Result.get_ok
      (Jwk_verify.parse_jwks_json
         (`Assoc
            [
              ( "keys",
                `List
                  [
                    jwk_with_fields
                      [ ("use", `Int 123); ("alg", `String "RS256") ];
                    jwk_with_fields [ ("use", `Bool true) ];
                    jwk_with_fields [ ("alg", `Int 123) ];
                    jwk_with_fields [ ("alg", `Bool true) ];
                  ] );
            ]))
  in
  Alcotest.(check int)
    "non-string use/alg JWKs skipped instead of treated as omitted" 0
    (List.length non_string_meta_jwks);

  (* Adversarial rejections: alg:none, HS256 confusion, tampered sig, expired, wrong nonce, wrong iss, wrong azp *)
  let none_tok = Oauth_mock_server.sign_unsigned_alg ~alg:"none" base_claims in
  (match
     Jwk_verify.verify_id_token ~jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s
       none_tok
   with
  | Error (Jwk_verify.Forbidden_algorithm "none") -> ()
  | _ -> Alcotest.fail "expected Forbidden_algorithm for alg:none");

  let hs256_tok =
    Oauth_mock_server.sign_unsigned_alg ~alg:"HS256" ~kid:kb1.rsa_kid
      base_claims
  in
  (match
     Jwk_verify.verify_id_token ~jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s
       hs256_tok
   with
  | Error (Jwk_verify.Forbidden_algorithm "HS256") -> ()
  | _ -> Alcotest.fail "expected Forbidden_algorithm for HS256 confusion");

  let tampered =
    (* Flip a character well inside the base64url signature payload so we never
       land on the unused trailing padding bits of a 256-byte RSA-2048 signature. *)
    let idx = String.length rs_tok - 10 in
    let flip = if rs_tok.[idx] = 'A' then 'B' else 'A' in
    let b = Bytes.of_string rs_tok in
    Bytes.set b idx flip;
    Bytes.to_string b
  in
  (match
     Jwk_verify.verify_id_token ~jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s
       tampered
   with
  | Error Jwk_verify.Invalid_signature -> ()
  | _ -> Alcotest.fail "expected Invalid_signature for tampered RS256");

  (match
     Jwk_verify.verify_id_token ~jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz"
       ~now_s:(now_s +. 1000.0) rs_tok
   with
  | Error (Jwk_verify.Token_expired _) -> ()
  | _ -> Alcotest.fail "expected Token_expired");

  (match
     Jwk_verify.verify_id_token ~jwks
       ~expected_issuer:"https://idp.camavel.test"
       ~expected_audience:"client-abc" ~expected_nonce:"wrong-nonce" ~now_s
       rs_tok
   with
  | Error Jwk_verify.Nonce_mismatch -> ()
  | _ -> Alcotest.fail "expected Nonce_mismatch");

  (match
     Jwk_verify.verify_id_token ~jwks ~expected_issuer:"https://wrong.test"
       ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s rs_tok
   with
  | Error (Jwk_verify.Issuer_mismatch _) -> ()
  | _ -> Alcotest.fail "expected Issuer_mismatch");

  let multi_aud_claims =
    `Assoc
      [
        ("iss", `String "https://idp.camavel.test");
        ("sub", `String "sub-42");
        ("aud", `List [ `String "client-abc"; `String "other-client" ]);
        ("azp", `String "other-client");
        ("exp", `Float (now_s +. 600.0));
        ("nonce", `String "nonce-xyz");
      ]
  in
  let bad_azp_tok =
    Oauth_mock_server.sign_rs256 ~key:kb1.rsa_priv ~kid:kb1.rsa_kid
      multi_aud_claims
  in
  match
    Jwk_verify.verify_id_token ~jwks ~expected_issuer:"https://idp.camavel.test"
      ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s
      bad_azp_tok
  with
  | Error (Jwk_verify.Azp_mismatch _) -> ()
  | _ -> Alcotest.fail "expected Azp_mismatch"

(* ------------------------------------------------------------------ *)
(* Suite: Es384                                                        *)
(* ------------------------------------------------------------------ *)

let hex_decode h =
  String.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let parse_keys keys =
  match Jwk_verify.parse_jwks_json (`Assoc [ ("keys", `List keys) ]) with
  | Ok jwks -> jwks
  | Error msg -> Alcotest.fail ("JWKS refused: " ^ msg)

let test_es384_published_vectors () =
  let open Yojson.Safe.Util in
  let file = Yojson.Safe.from_file "es384_wycheproof.json" in
  let checked = ref 0 in
  List.iter
    (fun group ->
      let key =
        match
          parse_keys
            [
              `Assoc
                [
                  ("kty", `String "EC");
                  ("crv", `String "P-384");
                  ("alg", `String "ES384");
                  ("x", member "x" group);
                  ("y", member "y" group);
                ];
            ]
        with
        | [ key ] -> key
        | _ -> Alcotest.fail "expected one P-384 key"
      in
      List.iter
        (fun case ->
          match case with
          | `List [ `Int id; `String msg; `String signature; `String result ] ->
              incr checked;
              Alcotest.(check bool)
                (Printf.sprintf "Wycheproof tcId %d" id)
                (result = "valid")
                (Jwk_verify.For_tests.verify_signature ~alg:Jwk_verify.ES384
                   ~signing_input:(hex_decode msg)
                   ~signature:(hex_decode signature) key)
          | _ -> Alcotest.fail "malformed vector file")
        (group |> member "tests" |> to_list))
    (file |> member "groups" |> to_list);
  Alcotest.(check int)
    "all vectors checked"
    (file |> member "numberOfTests" |> to_int)
    !checked

(* SEQUENCE { INTEGER r, INTEGER s }, the X.509 form that JWS does not use. *)
let der_signature (r, s) =
  let integer v =
    let v = "\x00" ^ v in
    Printf.sprintf "\x02%c%s" (Char.chr (String.length v)) v
  in
  let body = integer r ^ integer s in
  Printf.sprintf "\x30%c%s" (Char.chr (String.length body)) body

let test_es384_rejections () =
  let kb = Oauth_mock_server.generate_keys () in
  let now_s = 1_700_000_000.0 in
  let claims =
    `Assoc
      [
        ("iss", `String "https://idp.camavel.test");
        ("sub", `String "sub-384");
        ("aud", `String "client-abc");
        ("exp", `Float (now_s +. 600.0));
        ("nonce", `String "nonce-xyz");
      ]
  in
  let verify jwks tok =
    Jwk_verify.verify_id_token ~jwks ~expected_issuer:"https://idp.camavel.test"
      ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s tok
  in
  let expect label expected jwks tok =
    let show = function
      | Ok (_ : Jwk_verify.verified_claims) -> "accepted"
      | Error e -> Format.asprintf "%a" Jwk_verify.pp_verify_error e
    in
    Alcotest.(check string) label (show expected) (show (verify jwks tok))
  in
  let invalid = Error Jwk_verify.Invalid_signature in
  let unknown kid = Error (Jwk_verify.Unknown_kid (Some kid)) in
  let p384_jwk = Oauth_mock_server.p384_jwk in
  let key = kb.p384_priv and kid = kb.p384_kid in
  let sign = Oauth_mock_server.sign_es384 ~key ~kid in
  let tok = sign claims in
  let p384 = parse_keys [ p384_jwk ~kid kb.p384_pub ] in
  let untyped = parse_keys [ p384_jwk ~alg:None ~kid kb.p384_pub ] in
  (match (verify p384 tok, verify untyped tok) with
  | Ok a, Ok b ->
      Alcotest.(check (list string))
        "accepted with and without JWK alg" [ "sub-384"; "sub-384" ]
        [ a.sub; b.sub ]
  | _ -> Alcotest.fail "valid ES384 token refused");

  (* Some providers drop leading zero bytes from a coordinate. The private
     scalars 1, 2, 3, ... give the same keys in every run. *)
  let rec with_leading_zero ~offset scalar =
    let raw = Bytes.make 48 '\x00' in
    Bytes.set_uint16_be raw 46 scalar;
    let priv =
      Result.get_ok
        (Mirage_crypto_ec.P384.Dsa.priv_of_octets (Bytes.to_string raw))
    in
    let pub = Mirage_crypto_ec.P384.Dsa.pub_of_priv priv in
    let octets = Mirage_crypto_ec.P384.Dsa.pub_to_octets pub in
    if octets.[offset] = '\x00' then
      (priv, pub, String.sub octets (offset + 1) 47)
    else with_leading_zero ~offset (scalar + 1)
  in
  List.iter
    (fun (name, offset) ->
      let priv, pub, stripped = with_leading_zero ~offset 1 in
      let jwk =
        match p384_jwk ~kid pub with
        | `Assoc fields ->
            `Assoc
              ((name, `String (Oauth_mock_server.b64url stripped))
              :: List.remove_assoc name fields)
        | other -> other
      in
      match
        verify (parse_keys [ jwk ])
          (Oauth_mock_server.sign_es384 ~key:priv ~kid claims)
      with
      | Ok _ -> ()
      | Error e ->
          Alcotest.fail
            (Format.asprintf "47-byte %s: %a" name Jwk_verify.pp_verify_error e))
    [ ("x", 1); ("y", 49) ];

  (* Signature encoding *)
  let encoded label encode =
    expect label invalid p384
      (Oauth_mock_server.sign_es384 ~encode ~key ~kid claims)
  in
  encoded "DER signature" der_signature;
  encoded "truncated signature" (fun (r, s) -> r ^ String.sub s 0 47);
  encoded "trailing byte" (fun (r, s) -> r ^ s ^ "\x00");
  encoded "swapped r and s" (fun (r, s) -> s ^ r);
  encoded "zero signature" (fun _ -> String.make 96 '\x00');
  encoded "P-256 sized signature" (fun (r, s) ->
      String.sub r 0 32 ^ String.sub s 0 32);

  (* Wrong key or changed content *)
  let other_key, other_pub = Mirage_crypto_ec.P384.Dsa.generate () in
  expect "another P-384 key with the same kid" invalid p384
    (Oauth_mock_server.sign_es384 ~key:other_key ~kid claims);
  expect "published key replaced" invalid
    (parse_keys [ p384_jwk ~kid other_pub ])
    tok;
  (match String.split_on_char '.' tok with
  | [ h; _; s ] ->
      let changed =
        Oauth_mock_server.b64url {|{"iss":"https://idp.camavel.test"}|}
      in
      expect "changed payload" invalid p384
        (String.concat "." [ h; changed; s ])
  | _ -> Alcotest.fail "expected three JWT parts");
  expect "unknown kid" (unknown "missing") p384
    (Oauth_mock_server.sign_es384 ~key ~kid:"missing" claims);

  (* Algorithm and curve must match in both directions. *)
  let mock = parse_keys (Oauth_mock_server.jwks_of_bundle kb) in
  List.iter
    (fun jwks ->
      List.iter
        (fun alg ->
          expect
            (alg ^ " header, P-384 key")
            invalid jwks
            (Oauth_mock_server.sign_es384 ~alg ~key ~kid claims))
        [ "ES256"; "RS256"; "EdDSA" ])
    [ mock; untyped ];
  List.iter
    (fun (label, kid) ->
      expect
        ("ES384 header, " ^ label ^ " key")
        invalid mock
        (Oauth_mock_server.sign_es384 ~key ~kid claims))
    [ ("P-256", kb.ec_kid); ("RSA", kb.rsa_kid); ("Ed25519", kb.ed_kid) ];
  List.iter
    (fun alg ->
      expect
        (alg ^ " with a P-384 key")
        (Error (Jwk_verify.Forbidden_algorithm alg)) p384
        (Oauth_mock_server.sign_unsigned_alg ~alg ~kid claims))
    [ "none"; "HS256"; "HS384"; "ES512"; "es384" ];

  (* A declared JWK algorithm binds the key even when the key type fits. *)
  let rsa_jwk = List.hd (Oauth_mock_server.jwks_of_bundle kb) in
  let rsa_as_es256 =
    match rsa_jwk with
    | `Assoc fields ->
        `Assoc (("alg", `String "ES256") :: List.remove_assoc "alg" fields)
    | other -> other
  in
  expect "RS256 token, RSA key declared as ES256" invalid
    (parse_keys [ rsa_as_es256 ])
    (Oauth_mock_server.sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid claims);

  (* Unusable P-384 entries are skipped and leave the other keys available. *)
  let with_field name value = function
    | `Assoc fields -> `Assoc ((name, value) :: List.remove_assoc name fields)
    | other -> other
  in
  let good = p384_jwk ~kid kb.p384_pub in
  List.iter
    (fun (label, bad) ->
      let jwks = parse_keys [ bad; rsa_jwk ] in
      Alcotest.(check int) (label ^ ": key skipped") 1 (List.length jwks);
      expect (label ^ ": token refused") (unknown kid) jwks tok;
      match
        verify jwks
          (Oauth_mock_server.sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid claims)
      with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail (label ^ ": the RSA key must stay usable"))
    [
      ("declared ES256", p384_jwk ~alg:(Some "ES256") ~kid kb.p384_pub);
      ("declared ES512", p384_jwk ~alg:(Some "ES512") ~kid kb.p384_pub);
      ("P-256 curve name", p384_jwk ~crv:"P-256" ~kid kb.p384_pub);
      ("P-521 curve name", p384_jwk ~crv:"P-521" ~kid kb.p384_pub);
      ( "point not on the curve",
        with_field "y"
          (`String (Oauth_mock_server.b64url (String.make 48 '\x01')))
          good );
      ( "coordinate too long",
        with_field "x"
          (`String (Oauth_mock_server.b64url (String.make 49 '\x01')))
          good );
      ("invalid base64url", with_field "x" (`String "***") good);
      ("missing y", with_field "y" `Null good);
    ]

(* ------------------------------------------------------------------ *)
(* Suite 2: Provider_flows_and_csrf                                    *)
(* ------------------------------------------------------------------ *)

let extract_query_param uri name =
  match Uri.get_query_param uri name with
  | Some v -> v
  | None -> Alcotest.fail ("missing query param " ^ name)

let test_provider_flows_and_csrf () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let client_id = "camavel-test-client" in
  let raw_secret = "oauth_client_secret_value_999" in
  let client_secret =
    Result.get_ok (Camavel.Secret.of_nonempty_token raw_secret)
  in
  let mock =
    Oauth_mock_server.start ~sw ~net ~clock ~client_id ~client_secret:raw_secret
      ()
  in
  let base = Oauth_mock_server.base_url mock in
  let redirect_uri = Uri.of_string "http://127.0.0.1/auth/callback" in

  (* 1. OIDC Discovery + full PKCE S256 + JWKS key rotation + Secret redaction *)
  let oidc_cfg =
    match
      Provider.oidc_discover ~net ~clock ~name:"okta" ~issuer:base ~client_id
        ~client_secret ~redirect_uri ~allow_insecure_http_for_tests:true ()
    with
    | Ok c -> c
    | Error msg -> Alcotest.fail ("oidc_discover failed: " ^ msg)
  in
  let rendered_cfg = Format.asprintf "%a" Provider.pp_config oidc_cfg in
  Alcotest.(check bool)
    "pp_config redacts client_secret" false
    (contains_sub ~haystack:rendered_cfg ~needle:raw_secret);
  let oidc_client = Oauth_client.create ~net ~clock oidc_cfg in
  let session =
    Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
  in
  let redirect_resp =
    Oauth_client.begin_authorization oidc_client ~session
      ~redirect_to:"/dashboard" ()
  in
  Alcotest.(check int)
    "302 Found" 302
    (Camavel_http.Response.status redirect_resp);
  let loc_uri =
    Uri.of_string
      (Option.get (Camavel_http.Response.header redirect_resp "Location"))
  in
  let state = extract_query_param loc_uri "state" in
  let nonce = extract_query_param loc_uri "nonce" in
  let challenge = extract_query_param loc_uri "code_challenge" in
  Alcotest.(check string)
    "S256 challenge method" "S256"
    (extract_query_param loc_uri "code_challenge_method");
  Oauth_mock_server.register_auth_code mock ~code:"oidc_code_1"
    ~code_challenge:challenge ~nonce ~sub:"oidc-user-1"
    ~email:"alice@camavel.test" ~email_verified:true ~alg:`ES256 ();
  let cb_req =
    Camavel_http.Request.make ~meth:GET
      ~target:
        (Printf.sprintf "/auth/callback?code=oidc_code_1&state=%s"
           (Uri.pct_encode state))
      ()
  in
  let prof, mode, red =
    match Oauth_client.complete_callback oidc_client ~session cb_req with
    | Ok r -> r
    | Error err ->
        Alcotest.fail
          (Format.asprintf "oidc callback failed: %a" Oauth_client.pp_error err)
  in
  Alcotest.(check string) "provider okta" "okta" prof.provider;
  Alcotest.(check string) "sub" "oidc-user-1" prof.provider_user_id;
  Alcotest.(check (option string))
    "email" (Some "alice@camavel.test") prof.email;
  Alcotest.(check bool) "email_verified" true prof.email_verified;
  Alcotest.(check bool) "mode Login" true (mode = Oauth_client.Login);
  Alcotest.(check (option string)) "redirect_to" (Some "/dashboard") red;
  let rendered_prof = Format.asprintf "%a" Oauth_client.pp_profile prof in
  Alcotest.(check bool)
    "access_token redacted" false
    (contains_sub ~haystack:rendered_prof ~needle:"gho_secret_access_tok_999");
  Alcotest.(check bool)
    "refresh_token redacted" false
    (contains_sub ~haystack:rendered_prof ~needle:"rt_secret_refresh_tok_888");

  (* Replay attack with same callback request MUST fail with Missing_pending_state *)
  (match Oauth_client.complete_callback oidc_client ~session cb_req with
  | Error Oauth_client.Missing_pending_state -> ()
  | _ -> Alcotest.fail "expected Missing_pending_state on replay");

  (* Rotate JWKS keys on provider and verify Oauth_client auto-refreshes on Unknown_kid *)
  Oauth_mock_server.rotate_keys mock;
  let red2 = Oauth_client.begin_authorization oidc_client ~session () in
  let loc2 =
    Uri.of_string (Option.get (Camavel_http.Response.header red2 "Location"))
  in
  Oauth_mock_server.register_auth_code mock ~code:"oidc_code_rot"
    ~code_challenge:(extract_query_param loc2 "code_challenge")
    ~nonce:(extract_query_param loc2 "nonce")
    ~sub:"oidc-user-rot" ~email:"rot@camavel.test" ~email_verified:true
    ~alg:`EdDSA ();
  let cb_rot =
    Camavel_http.Request.make ~meth:GET
      ~target:
        (Printf.sprintf "/auth/callback?code=oidc_code_rot&state=%s"
           (Uri.pct_encode (extract_query_param loc2 "state")))
      ()
  in
  (match Oauth_client.complete_callback oidc_client ~session cb_rot with
  | Ok (p, _, _) ->
      Alcotest.(check string) "rotated sub" "oidc-user-rot" p.provider_user_id
  | Error err ->
      Alcotest.fail
        (Format.asprintf "JWKS rotation failed: %a" Oauth_client.pp_error err));

  (* An ES384 provider signs in through the same discovery and callback path. *)
  let red384 = Oauth_client.begin_authorization oidc_client ~session () in
  let loc384 =
    Uri.of_string (Option.get (Camavel_http.Response.header red384 "Location"))
  in
  Oauth_mock_server.register_auth_code mock ~code:"oidc_code_384"
    ~code_challenge:(extract_query_param loc384 "code_challenge")
    ~nonce:(extract_query_param loc384 "nonce")
    ~sub:"oidc-user-384" ~email:"es384@camavel.test" ~email_verified:true
    ~alg:`ES384 ();
  let cb384 =
    Camavel_http.Request.make ~meth:GET
      ~target:
        (Printf.sprintf "/auth/callback?code=oidc_code_384&state=%s"
           (Uri.pct_encode (extract_query_param loc384 "state")))
      ()
  in
  (match Oauth_client.complete_callback oidc_client ~session cb384 with
  | Ok (p, _, _) ->
      Alcotest.(check string) "ES384 sub" "oidc-user-384" p.provider_user_id
  | Error err ->
      Alcotest.fail
        (Format.asprintf "ES384 flow failed: %a" Oauth_client.pp_error err));

  (* CSRF state mismatch rejected *)
  let _ = Oauth_client.begin_authorization oidc_client ~session () in
  let bad_state_req =
    Camavel_http.Request.make ~meth:GET
      ~target:"/auth/callback?code=whatever&state=forged_state" ()
  in
  (match Oauth_client.complete_callback oidc_client ~session bad_state_req with
  | Error Oauth_client.State_mismatch -> ()
  | _ -> Alcotest.fail "expected State_mismatch");

  (* 2. Google preset over mock endpoints *)
  let google_endpoints : Provider.endpoints =
    {
      issuer = Some base;
      authorization_endpoint = Uri.of_string (base ^ "/authorize");
      token_endpoint = Uri.of_string (base ^ "/token");
      jwks_uri = Some (Uri.of_string (base ^ "/.well-known/jwks.json"));
      userinfo_endpoint = Some (Uri.of_string (base ^ "/userinfo"));
      emails_endpoint = None;
    }
  in
  let google_cfg =
    Result.get_ok
      (Provider.google ~client_id ~client_secret ~redirect_uri
         ~endpoints:google_endpoints ~allow_insecure_http_for_tests:true ())
  in
  let google_client = Oauth_client.create ~net ~clock google_cfg in
  let g_red = Oauth_client.begin_authorization google_client ~session () in
  let g_loc =
    Uri.of_string (Option.get (Camavel_http.Response.header g_red "Location"))
  in
  Oauth_mock_server.register_auth_code mock ~code:"g_code_1"
    ~code_challenge:(extract_query_param g_loc "code_challenge")
    ~nonce:(extract_query_param g_loc "nonce")
    ~sub:"google-sub-1" ~email:"goog@camavel.test" ~email_verified:true ();
  let g_cb =
    Camavel_http.Request.make ~meth:GET
      ~target:
        (Printf.sprintf "/auth/callback?code=g_code_1&state=%s"
           (Uri.pct_encode (extract_query_param g_loc "state")))
      ()
  in
  (match Oauth_client.complete_callback google_client ~session g_cb with
  | Ok (p, _, _) ->
      Alcotest.(check string) "google provider" "google" p.provider;
      Alcotest.(check string) "google sub" "google-sub-1" p.provider_user_id
  | Error err ->
      Alcotest.fail
        (Format.asprintf "google flow failed: %a" Oauth_client.pp_error err));

  (* 3. GitHub preset with primary+verified /user/emails resolution *)
  let gh_endpoints : Provider.endpoints =
    {
      issuer = None;
      authorization_endpoint = Uri.of_string (base ^ "/authorize");
      token_endpoint = Uri.of_string (base ^ "/token");
      jwks_uri = None;
      userinfo_endpoint = Some (Uri.of_string (base ^ "/user"));
      emails_endpoint = Some (Uri.of_string (base ^ "/user/emails"));
    }
  in
  let gh_cfg =
    Result.get_ok
      (Provider.github ~client_id ~client_secret ~redirect_uri
         ~endpoints:gh_endpoints ~allow_insecure_http_for_tests:true ())
  in
  let gh_client = Oauth_client.create ~net ~clock gh_cfg in
  let gh_red = Oauth_client.begin_authorization gh_client ~session () in
  let gh_loc =
    Uri.of_string (Option.get (Camavel_http.Response.header gh_red "Location"))
  in
  Oauth_mock_server.register_auth_code mock ~code:"gh_code_1"
    ~code_challenge:(extract_query_param gh_loc "code_challenge")
    ~nonce:"unused" ~sub:"987654" ~email:"ignored" ~email_verified:true ();
  let gh_cb =
    Camavel_http.Request.make ~meth:GET
      ~target:
        (Printf.sprintf "/auth/callback?code=gh_code_1&state=%s"
           (Uri.pct_encode (extract_query_param gh_loc "state")))
      ()
  in
  match Oauth_client.complete_callback gh_client ~session gh_cb with
  | Ok (p, _, _) ->
      Alcotest.(check string) "github provider" "github" p.provider;
      Alcotest.(check string) "github id" "987654" p.provider_user_id;
      Alcotest.(check (option string))
        "primary+verified github email" (Some "mona@camavel.test") p.email;
      Alcotest.(check bool) "github email_verified" true p.email_verified
  | Error err ->
      Alcotest.fail
        (Format.asprintf "github flow failed: %a" Oauth_client.pp_error err)

(* ------------------------------------------------------------------ *)
(* Suite 3: Account_linking_and_migrations                             *)
(* ------------------------------------------------------------------ *)

let make_profile ~provider ~sub ?email ~email_verified () : Oauth_client.profile
    =
  {
    provider;
    provider_user_id = sub;
    email;
    email_verified;
    display_name = Some "Test User";
    avatar_url = None;
    tokens =
      {
        access_token =
          Result.get_ok (Camavel.Secret.of_nonempty_token "tok_123");
        token_type = "Bearer";
        expires_in_s = Some 3600;
        refresh_token = None;
        id_token = None;
        scope = None;
      };
  }

let run_linking_suite ~clock pool =
  Oauth_identities.ensure_registered ();
  let next_uuid =
    let seq = ref 10 in
    fun () ->
      incr seq;
      Printf.sprintf "33333333-3333-4333-8333-%012d" !seq
  in
  let new_user_id () =
    Result.get_ok (Camavel_shared.Ids.User_id.of_string (next_uuid ()))
  in
  let is_pg = Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres in
  let insert_local_user ~email ~verified_at =
    let uid = new_user_id () in
    let uid_str = Camavel_shared.Ids.User_id.to_string uid in
    let sql =
      if is_pg then
        "INSERT INTO users (id, email, password_hash, email_verified_at) \
         VALUES (?::text::uuid, ?, ?, ?::text::timestamptz)"
      else
        "INSERT INTO users (id, email, password_hash, email_verified_at) \
         VALUES (?, ?, ?, ?)"
    in
    let req =
      Caqti_request.Infix.(
        Caqti_type.(t4 string string string (option string))
        ->. Caqti_type.unit
        @@ sql)
    in
    Camavel_db.Query.On_pool.exec ~name:"test.insert_local_user" pool req
      (uid_str, email, "$argon2id$v=19$m=19456,t=2,p=1$fake$fake", verified_at);
    uid
  in
  let get_password_hash uid =
    let sql =
      if is_pg then "SELECT password_hash FROM users WHERE id = ?::text::uuid"
      else "SELECT password_hash FROM users WHERE id = ?"
    in
    let req =
      Caqti_request.Infix.((Caqti_type.string ->! Caqti_type.string) @@ sql)
    in
    Camavel_db.Query.On_pool.find ~name:"test.get_pw" pool req
      (Camavel_shared.Ids.User_id.to_string uid)
  in

  let local_verified_uid =
    insert_local_user ~email:"verified@camavel.test"
      ~verified_at:(Some "2026-01-01T00:00:00Z")
  in
  let _local_unverified_uid =
    insert_local_user ~email:"unverified-local@camavel.test" ~verified_at:None
  in

  (* 1. Attacker with unverified OAuth email blocked unconditionally *)
  let sess =
    Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
  in
  let unverified_prof =
    make_profile ~provider:"github" ~sub:"att-1" ~email:"verified@camavel.test"
      ~email_verified:false ()
  in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:sess
       ~policy:Auto_link_verified_only ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Login unverified_prof
   with
  | Error (Oauth_identities.Unverified_email_link_blocked _) -> ()
  | _ -> Alcotest.fail "must block unverified provider email");

  (* 2. Existing verified account blocked under Require_explicit_link (anti-pre-hijacking) *)
  let verified_prof =
    make_profile ~provider:"google" ~sub:"goog-v1"
      ~email:"verified@camavel.test" ~email_verified:true ()
  in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:sess
       ~policy:Require_explicit_link ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Login verified_prof
   with
  | Error (Oauth_identities.Account_exists_requires_login_to_link _) -> ()
  | _ -> Alcotest.fail "must require explicit link under Require_explicit_link");

  (* 3. Local unverified account blocked even under Auto_link_verified_only *)
  let unv_local_prof =
    make_profile ~provider:"google" ~sub:"goog-u1"
      ~email:"unverified-local@camavel.test" ~email_verified:true ()
  in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:sess
       ~policy:Auto_link_verified_only ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Login unv_local_prof
   with
  | Error (Oauth_identities.Unverified_email_link_blocked _) -> ()
  | _ -> Alcotest.fail "must require local email_verified_at for auto-link");

  (* 4. Double-verified auto-link succeeds and rotates session ID + CSRF secret *)
  let id_before = Camavel_http.Session.id sess in
  let csrf_before = Camavel_http.Session.csrf_secret sess in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:sess
       ~policy:Auto_link_verified_only ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Login verified_prof
   with
  | Ok (Oauth_identities.Auto_linked_verified_user p) ->
      Alcotest.(check bool)
        "linked to local verified user" true
        (Camavel_shared.Ids.User_id.equal p.user_id local_verified_uid);
      Alcotest.(check bool)
        "session id rotated" false
        (String.equal id_before (Camavel_http.Session.id sess));
      Alcotest.(check bool)
        "csrf secret rotated" false
        (String.equal csrf_before (Camavel_http.Session.csrf_secret sess))
  | _ -> Alcotest.fail "expected Auto_linked_verified_user");

  (* 5. Provisioning brand-new OAuth user stores !oauth_locked sentinel *)
  let new_sess =
    Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
  in
  let fresh_prof =
    make_profile ~provider:"github" ~sub:"gh-new-1"
      ~email:"brandnew@camavel.test" ~email_verified:true ()
  in
  let provisioned_uid =
    match
      Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:new_sess
        ~policy:Require_explicit_link ~new_user_id ~new_identity_id:next_uuid
        ~mode:Oauth_client.Login fresh_prof
    with
    | Ok (Oauth_identities.Provisioned_new_user p) -> p.user_id
    | _ -> Alcotest.fail "expected Provisioned_new_user"
  in
  Alcotest.(check string)
    "locked sentinel stored" Oauth_identities.locked_oauth_password_sentinel
    (get_password_hash provisioned_uid);
  Alcotest.(check bool)
    "Password.of_phc_string rejects !oauth_locked" true
    (Result.is_error
       (Camavel.Auth.Password.of_phc_string
          Oauth_identities.locked_oauth_password_sentinel));

  (* 6. Already_linked_to_another_user blocked in Link_existing_account mode *)
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:new_sess
       ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Link_existing_account verified_prof
   with
  | Error
      (Oauth_identities.Already_linked_to_another_user { provider = "google" })
    ->
      ()
  | _ -> Alcotest.fail "expected Already_linked_to_another_user");

  (* 6b. Link_existing_account without an authenticated session fails closed
     with Session_required for both existing and unseen OAuth identities. *)
  let anon_sess =
    Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
  in
  let anon_id_before = Camavel_http.Session.id anon_sess in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:anon_sess
       ~policy:Auto_link_verified_only ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Link_existing_account verified_prof
   with
  | Error Oauth_identities.Session_required ->
      Alcotest.(check bool)
        "unauthenticated session stays unauthenticated (existing identity)" true
        (Option.is_none (Camavel_http.Session.principal anon_sess));
      Alcotest.(check string)
        "session id untouched on Session_required" anon_id_before
        (Camavel_http.Session.id anon_sess)
  | _ ->
      Alcotest.fail
        "expected Session_required for existing identity in \
         Link_existing_account");
  let unseen_prof =
    make_profile ~provider:"github" ~sub:"gh-unseen-anon-link"
      ~email:"unseen-anon@camavel.test" ~email_verified:true ()
  in
  (match
     Oauth_identities.resolve_and_sign_in ~pool ~clock ~session:anon_sess
       ~policy:Auto_link_verified_only ~new_user_id ~new_identity_id:next_uuid
       ~mode:Oauth_client.Link_existing_account unseen_prof
   with
  | Error Oauth_identities.Session_required ->
      Alcotest.(check bool)
        "unauthenticated session stays unauthenticated (unseen identity)" true
        (Option.is_none (Camavel_http.Session.principal anon_sess));
      Alcotest.(check bool)
        "no identity inserted when Link_existing_account lacks session" true
        (Option.is_none
           (Oauth_identities.find_by_provider_subject pool ~provider:"github"
              ~provider_user_id:"gh-unseen-anon-link"))
  | _ ->
      Alcotest.fail
        "expected Session_required for unseen identity in Link_existing_account");

  (* 7. Returning login finds existing identity and list_for_user + unlink work *)
  let list_before =
    Oauth_identities.list_for_user pool ~user_id:provisioned_uid
  in
  Alcotest.(check int) "1 linked identity" 1 (List.length list_before);
  let unlinked =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Oauth_identities.unlink tx ~user_id:provisioned_uid
                ~provider:"github")))
  in
  Alcotest.(check int) "unlinked 1" 1 unlinked;
  Alcotest.(check bool)
    "identity removed" true
    (Option.is_none
       (Oauth_identities.find_by_provider_subject pool ~provider:"github"
          ~provider_user_id:"gh-new-1"));

  (* 8. FK ON DELETE CASCADE cleans up oauth_identities when user is deleted *)
  let del_sql =
    if is_pg then "DELETE FROM users WHERE id = ?::text::uuid"
    else "DELETE FROM users WHERE id = ?"
  in
  let del_req =
    Caqti_request.Infix.((Caqti_type.string ->. Caqti_type.unit) @@ del_sql)
  in
  Camavel_db.Query.On_pool.exec ~name:"test.delete_user" pool del_req
    (Camavel_shared.Ids.User_id.to_string local_verified_uid);
  Alcotest.(check bool)
    "cascade deleted oauth_identities row" true
    (Option.is_none
       (Oauth_identities.find_by_provider_subject pool ~provider:"google"
          ~provider_user_id:"goog-v1"))

let exec_ddl_statements pool sql =
  String.split_on_char ';' sql
  |> List.map String.trim
  |> List.filter (fun s -> String.length s > 0)
  |> List.iter (fun stmt ->
      let req =
        Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) @@ stmt)
      in
      Camavel_db.Query.On_pool.exec ~name:"test.ddl" pool req ())

let test_account_linking_and_migrations () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  if Camavel_db.Pool.sqlite_version_supported () then (
    let tmp_db =
      Filename.concat
        (Filename.get_temp_dir_name ())
        (Printf.sprintf "camavel_oauth_test_%d.sqlite3" (Unix.getpid ()))
    in
    (try Unix.unlink tmp_db with Unix.Unix_error _ -> ());
    Fun.protect
      ~finally:(fun () -> try Unix.unlink tmp_db with Unix.Unix_error _ -> ())
      (fun () ->
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config:
            (Camavel_db.Pool.default_config
               (Uri.of_string ("sqlite3://" ^ tmp_db)))
          (fun pool ->
            exec_ddl_statements pool
              "CREATE TABLE users (id TEXT PRIMARY KEY, email TEXT NOT NULL \
               UNIQUE, password_hash TEXT NOT NULL, email_verified_at TEXT, \
               created_at TEXT NOT NULL DEFAULT \
               (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')));";
            exec_ddl_statements pool Oauth_identities.Migration.sqlite_sql;
            run_linking_suite ~clock pool)))
  else
    Printf.eprintf
      "SKIP: OAuth SQLite account-linking coverage requires SQLite %s \
       (RETURNING); linked SQLite is %s\n\
       %!"
      Camavel_db.Pool.sqlite_minimum_version
      (Camavel_db.Pool.sqlite_version ());

  (* Optional PostgreSQL 16 verification when DATABASE_URL is configured *)
  match Sys.getenv_opt "DATABASE_URL" with
  | Some raw_url
    when String.starts_with ~prefix:"postgres" (String.trim raw_url) ->
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config:
          (Camavel_db.Pool.default_config (Uri.of_string (String.trim raw_url)))
        (fun pool ->
          exec_ddl_statements pool
            "DROP TABLE IF EXISTS oauth_identities; DROP TABLE IF EXISTS users \
             CASCADE;";
          exec_ddl_statements pool
            "CREATE TABLE users (id UUID PRIMARY KEY, email TEXT NOT NULL \
             UNIQUE, password_hash TEXT NOT NULL, email_verified_at \
             TIMESTAMPTZ, created_at TIMESTAMPTZ NOT NULL DEFAULT now());";
          exec_ddl_statements pool Oauth_identities.Migration.postgres_sql;
          run_linking_suite ~clock pool)
  | _ -> ()

let () =
  Alcotest.run "camavel_driver_oauth"
    [
      ( "Pkce_and_jwks",
        [
          Alcotest.test_case
            "RFC 7636 PKCE S256, RS256/ES256/EdDSA JWKS, and JWT confusion \
             rejections"
            `Quick test_pkce_and_jwks;
        ] );
      ( "Es384",
        [
          Alcotest.test_case "Wycheproof P-384 and SHA-384 vectors" `Quick
            test_es384_published_vectors;
          Alcotest.test_case "Curve, encoding, algorithm, and key ID mismatches"
            `Quick test_es384_rejections;
        ] );
      ( "Provider_flows_and_csrf",
        [
          Loopback_case.test_case
            "GitHub, Google, OIDC Discovery, JWKS rotation, replay/CSRF, and \
             Secret redaction"
            `Quick test_provider_flows_and_csrf;
        ] );
      ( "Account_linking_and_migrations",
        [
          Alcotest.test_case
            "Dual-dialect oauth_identities migration, FK cascade, takeover \
             prevention, and !oauth_locked"
            `Quick test_account_linking_and_migrations;
        ] );
    ]
