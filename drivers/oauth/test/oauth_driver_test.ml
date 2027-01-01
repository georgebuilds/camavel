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

  (* JWK with unsupported alg (e.g. PS384) or non-sig use must be skipped rather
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
            [ ("keys", `List [ jwk_with_fields [ ("alg", `String "PS384") ] ]) ]))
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
  | _ -> Alcotest.fail "expected PS384 JWK to be rejected for RS256 token");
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

let with_field name value = function
  | `Assoc fields -> `Assoc ((name, value) :: List.remove_assoc name fields)
  | other -> other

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
  expect "RS256 token, RSA key declared as ES256" (unknown kb.rsa_kid)
    (parse_keys [ rsa_as_es256 ])
    (Oauth_mock_server.sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid claims);

  (* Unusable P-384 entries are skipped and leave the other keys available. *)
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
(* Suite: Policy and input checks                                      *)
(* ------------------------------------------------------------------ *)

let now_s = 1_700_000_000.0

let standard_claims =
  `Assoc
    [
      ("iss", `String "https://idp.camavel.test");
      ("sub", `String "sub-policy");
      ("aud", `String "client-abc");
      ("exp", `Float (now_s +. 600.0));
      ("nonce", `String "nonce-xyz");
    ]

let verify ?policy ?trusted_audiences jwks tok =
  Jwk_verify.verify_id_token ~jwks ~expected_issuer:"https://idp.camavel.test"
    ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s ?policy
    ?trusted_audiences tok

let outcome = function
  | Ok (_ : Jwk_verify.verified_claims) -> "accepted"
  | Error e -> Format.asprintf "%a" Jwk_verify.pp_verify_error e

let check_outcome label expected actual =
  Alcotest.(check string) label (outcome expected) (outcome actual)

let check_accepted label = function
  | Ok (_ : Jwk_verify.verified_claims) -> ()
  | Error _ as refused -> Alcotest.fail (label ^ ": " ^ outcome refused)

let policy_of algs = Result.get_ok (Jwk_verify.Policy.of_algs algs)

let signers kb =
  let open Oauth_mock_server in
  [
    ( Jwk_verify.RS256,
      "RS256",
      kb.rsa_kid,
      fun claims -> sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid claims );
    (ES256, "ES256", kb.ec_kid, sign_es256 ~key:kb.ec_priv ~kid:kb.ec_kid);
    ( ES384,
      "ES384",
      kb.p384_kid,
      fun claims -> sign_es384 ~key:kb.p384_priv ~kid:kb.p384_kid claims );
    ( EdDSA,
      "EdDSA",
      kb.ed_kid,
      fun claims -> sign_eddsa ~key:kb.ed_priv ~kid:kb.ed_kid claims );
    ( PS256,
      "PS256",
      kb.pss_kid,
      fun claims -> sign_ps256 ~key:kb.pss_priv ~kid:kb.pss_kid claims );
  ]

let every_algorithm = policy_of [ RS256; PS256; ES256; ES384; EdDSA ]

let test_policy () =
  let open Jwk_verify in
  let kb = Oauth_mock_server.generate_keys () in
  let jwks = parse_keys (Oauth_mock_server.jwks_of_bundle kb) in
  Alcotest.(check bool)
    "an empty policy is refused" true
    (Policy.of_algs [] = Error `Empty);
  let all = signers kb in
  List.iter
    (fun (alg, name, _, sign) ->
      let tok = sign standard_claims in
      (* PS256 needs a policy that lists it. *)
      let in_default = alg <> PS256 in
      Alcotest.(check bool)
        (name ^ " is in the default")
        in_default
        (Policy.allows Policy.default alg);
      let label = name ^ " without a policy" in
      if in_default then check_accepted label (verify jwks tok)
      else
        check_outcome label (Error (Forbidden_algorithm name)) (verify jwks tok);
      List.iter
        (fun (allowed, allowed_name, _, _) ->
          let policy = policy_of [ allowed ] in
          let label = Printf.sprintf "%s token, %s policy" name allowed_name in
          if allowed = alg then check_accepted label (verify ~policy jwks tok)
          else
            check_outcome label (Error (Forbidden_algorithm name))
              (verify ~policy jwks tok))
        all;
      (* Every other algorithm together still does not admit this one. *)
      let others =
        List.filter_map
          (fun (a, _, _, _) -> if a = alg then None else Some a)
          all
      in
      check_outcome
        (name ^ " token, policy with the others")
        (Error (Forbidden_algorithm name))
        (verify ~policy:(policy_of others) jwks tok);
      (* The policy is checked first: an empty key set would be [Unknown_kid]. *)
      check_outcome
        (name ^ " refused before key selection")
        (Error (Forbidden_algorithm name))
        (verify ~policy:(policy_of others) [] tok))
    all;
  List.iter
    (fun alg ->
      check_outcome
        (alg ^ " is refused whatever the policy")
        (Error (Forbidden_algorithm alg))
        (verify ~policy:every_algorithm jwks
           (Oauth_mock_server.sign_unsigned_alg ~alg ~kid:kb.rsa_kid
              standard_claims)))
    [
      "none";
      "HS256";
      "HS384";
      "HS512";
      "RS384";
      "PS384";
      "PS512";
      "ps256";
      "Ed448";
      "ed25519";
    ]

(* A correctly signed RS256 token with any header, so that only the header can be
   the reason for a refusal. *)
let sign_rs256_header ~key fields =
  let encode json = Oauth_mock_server.b64url (Yojson.Safe.to_string json) in
  let signing_input =
    encode (`Assoc (("alg", `String "RS256") :: fields))
    ^ "." ^ encode standard_claims
  in
  let signature =
    Mirage_crypto_pk.Rsa.PKCS1.sign ~hash:`SHA256 ~key (`Message signing_input)
  in
  signing_input ^ "." ^ Oauth_mock_server.b64url signature

let test_token_headers () =
  let kb = Oauth_mock_server.generate_keys () in
  let jwks = parse_keys (Oauth_mock_server.jwks_of_bundle kb) in
  let sign = sign_rs256_header ~key:kb.rsa_priv in
  let kid = ("kid", `String kb.rsa_kid) in
  check_accepted "plain header" (verify jwks (sign [ kid ]));
  check_accepted "header without a kid" (verify jwks (sign []));
  check_accepted "an unknown header that is not critical"
    (verify jwks (sign [ kid; ("x-note", `String "hello") ]));
  let crit =
    Error (Jwk_verify.Malformed_jwt "Unsupported critical header (\"crit\")")
  in
  List.iter
    (fun (label, value, extra) ->
      check_outcome ("crit: " ^ label) crit
        (verify jwks (sign ((kid :: extra) @ [ ("crit", value) ]))))
    [
      ( "unknown extension",
        `List [ `String "x-note" ],
        [ ("x-note", `String "hello") ] );
      ("extension that is absent", `List [ `String "x-note" ], []);
      ("b64", `List [ `String "b64" ], [ ("b64", `Bool true) ]);
      ("registered name", `List [ `String "alg" ], []);
      ("empty list", `List [], []);
      ("null", `Null, []);
      ("string", `String "x-note", []);
      ("object", `Assoc [], []);
      ("list of numbers", `List [ `Int 1 ], []);
    ];
  List.iter
    (fun (label, value) ->
      check_outcome ("kid: " ^ label)
        (Error (Jwk_verify.Malformed_jwt "\"kid\" must be a string"))
        (verify jwks (sign [ ("kid", value) ])))
    [
      ("number", `Int 5);
      ("null", `Null);
      ("boolean", `Bool true);
      ("list", `List [ `String kb.rsa_kid ]);
      ("object", `Assoc []);
    ]

let without_field name = function
  | `Assoc fields -> `Assoc (List.remove_assoc name fields)
  | other -> other

let test_skipped_keys () =
  let kb = Oauth_mock_server.generate_keys () in
  let rsa, p256, p384, ed, pss =
    match Oauth_mock_server.jwks_of_bundle kb with
    | [ rsa; p256; p384; ed; pss ] -> (rsa, p256, p384, ed, pss)
    | _ -> Alcotest.fail "expected five keys"
  in
  let b64 raw = `String (Oauth_mock_server.b64url raw) in
  let ops names = `List (List.map (fun op -> `String op) names) in
  let all = signers kb in
  (* The bad key comes first, so it cannot end the parse of the others. *)
  let check_skipped alg good (label, bad) =
    let others =
      List.filter (fun k -> k != good) [ rsa; p256; p384; ed; pss ]
    in
    let jwks = parse_keys (bad :: others) in
    Alcotest.(check int) (label ^ ": one key skipped") 4 (List.length jwks);
    List.iter
      (fun (a, name, kid, sign) ->
        let result =
          verify ~policy:every_algorithm jwks (sign standard_claims)
        in
        if a = alg then
          check_outcome
            (Printf.sprintf "%s: its %s token is refused" label name)
            (Error (Jwk_verify.Unknown_kid (Some kid))) result
        else
          check_accepted
            (Printf.sprintf "%s: %s stays available" label name)
            result)
      all
  in
  List.iter
    (check_skipped Jwk_verify.RS256 rsa)
    [
      ("RSA without n", without_field "n" rsa);
      ("RSA without e", without_field "e" rsa);
      ("RSA n is a number", with_field "n" (`Int 5) rsa);
      ("RSA n is not base64url", with_field "n" (`String "***") rsa);
      ("RSA n is empty", with_field "n" (`String "") rsa);
      ("RSA e is 1", with_field "e" (b64 "\x01") rsa);
      ("RSA without kty", without_field "kty" rsa);
      ("RSA declared ES256", with_field "alg" (`String "ES256") rsa);
    ];
  List.iter
    (check_skipped Jwk_verify.ES256 p256)
    [
      ("P-256 without y", without_field "y" p256);
      ("P-256 x is not base64url", with_field "x" (`String "***") p256);
      ("P-256 x is too long", with_field "x" (b64 (String.make 33 '\x01')) p256);
      ( "P-256 point is not on the curve",
        with_field "y" (b64 (String.make 32 '\x01')) p256 );
      ("P-256 declared RS256", with_field "alg" (`String "RS256") p256);
    ];
  List.iter
    (check_skipped Jwk_verify.EdDSA ed)
    [
      ("Ed25519 without x", without_field "x" ed);
      ("Ed25519 x is not base64url", with_field "x" (`String "***") ed);
      ("Ed25519 x is too short", with_field "x" (b64 "short") ed);
      ("Ed25519 declared ES256", with_field "alg" (`String "ES256") ed);
      ("Ed25519 declared Ed448", with_field "alg" (`String "Ed448") ed);
      ("Ed448 curve name", with_field "crv" (`String "Ed448") ed);
    ];
  List.iter
    (check_skipped Jwk_verify.PS256 pss)
    [
      ("RSA declared PS384", with_field "alg" (`String "PS384") pss);
      ("RSA declared PS512", with_field "alg" (`String "PS512") pss);
      ("RSA declared Ed25519", with_field "alg" (`String "Ed25519") pss);
    ];
  List.iter
    (fun (alg, key, label) ->
      check_skipped alg key
        (label ^ " declared PS256", with_field "alg" (`String "PS256") key))
    [
      (Jwk_verify.ES256, p256, "P-256");
      (ES384, p384, "P-384");
      (EdDSA, ed, "Ed25519");
    ];
  (* Members that every key type shares *)
  List.iter
    (fun (alg, name, good) ->
      List.iter
        (fun (label, member, value) ->
          check_skipped alg good
            (name ^ " " ^ label, with_field member value good))
        [
          ("key_ops encrypt", "key_ops", ops [ "encrypt" ]);
          ("key_ops sign", "key_ops", ops [ "sign" ]);
          ("key_ops empty", "key_ops", ops []);
          ("key_ops string", "key_ops", `String "verify");
          ("key_ops null", "key_ops", `Null);
          ("key_ops mixed types", "key_ops", `List [ `String "verify"; `Int 1 ]);
          ("kid number", "kid", `Int 5);
          ("kid null", "kid", `Null);
          ("use enc", "use", `String "enc");
        ];
      List.iter
        (fun names ->
          let jwks = parse_keys [ with_field "key_ops" (ops names) good ] in
          let _, _, _, sign = List.find (fun (a, _, _, _) -> a = alg) all in
          check_accepted
            (name ^ " key_ops with verify")
            (verify ~policy:every_algorithm jwks (sign standard_claims)))
        [ [ "verify" ]; [ "sign"; "verify" ] ])
    [
      (Jwk_verify.RS256, "RSA", rsa);
      (PS256, "RSA for PS256", pss);
      (ES256, "P-256", p256);
      (ES384, "P-384", p384);
      (EdDSA, "Ed25519", ed);
    ];
  (* Entries that are not keys *)
  Alcotest.(check int)
    "entries that are not objects are skipped" 1
    (List.length (parse_keys [ `Null; `Int 1; `String "key"; `List []; rsa ]));
  let sign_rsa = sign_rs256_header ~key:kb.rsa_priv in
  check_outcome "a skipped key does not verify a token without a kid"
    (Error Jwk_verify.Invalid_signature)
    (verify
       (parse_keys [ with_field "key_ops" (ops [ "encrypt" ]) rsa; p256 ])
       (sign_rsa []));
  (* A document without a key list is still an error, not an empty key set. *)
  List.iter
    (fun (label, json) ->
      Alcotest.(check bool)
        label true
        (Result.is_error (Jwk_verify.parse_jwks_json json)))
    [
      ("document is a list", `List [ rsa ]);
      ("keys is missing", `Assoc []);
      ("keys is an object", `Assoc [ ("keys", rsa) ]);
    ]

let test_rsa_key_size () =
  let kid = "sized" in
  let check_size bits accepted =
    let key = Mirage_crypto_pk.Rsa.generate ~bits () in
    let pub = Mirage_crypto_pk.Rsa.pub_of_priv key in
    Alcotest.(check int) "modulus size" bits (Z.numbits pub.n);
    List.iter
      (fun (alg, name, tok) ->
        let verify = verify ~policy:(policy_of [ alg ]) in
        let parsed =
          verify
            (parse_keys [ Oauth_mock_server.rsa_jwk ~alg:name ~kid pub ])
            tok
        in
        (* [jwk] is a public type, so a key can also arrive without the
           parser. *)
        let direct =
          verify
            [ { Jwk_verify.kid = Some kid; alg = None; key = `Rsa pub } ]
            tok
        in
        let label = Printf.sprintf "%s with %d-bit RSA" name bits in
        if accepted then (
          check_accepted label parsed;
          check_accepted (label ^ " built directly") direct)
        else (
          check_outcome label (Error (Jwk_verify.Unknown_kid (Some kid))) parsed;
          check_outcome
            (label ^ " built directly")
            (Error Jwk_verify.Invalid_signature) direct))
      [
        ( Jwk_verify.RS256,
          "RS256",
          Oauth_mock_server.sign_rs256 ~key ~kid standard_claims );
        (PS256, "PS256", Oauth_mock_server.sign_ps256 ~key ~kid standard_claims);
      ]
  in
  check_size 1024 false;
  check_size 2047 false;
  check_size 2048 true;
  (* PSS encodes one bit less than the modulus, so 2049 bits needs one byte less
     than the signature has. *)
  check_size 2049 true;
  check_size 3072 true;
  check_size 4096 true

(* ------------------------------------------------------------------ *)
(* Suite: Repeated JSON members and key metadata                       *)
(* ------------------------------------------------------------------ *)

let sign_rs256_raw ~key ~header ~payload =
  let b64 = Oauth_mock_server.b64url in
  let signing_input = b64 header ^ "." ^ b64 payload in
  signing_input ^ "."
  ^ b64
      (Mirage_crypto_pk.Rsa.PKCS1.sign ~hash:`SHA256 ~key
         (`Message signing_input))

let both_orders a b = [ a ^ "," ^ b; b ^ "," ^ a ]

let test_repeated_token_members () =
  let kb = Oauth_mock_server.generate_keys () in
  let jwks = parse_keys (Oauth_mock_server.jwks_of_bundle kb) in
  let kid = Printf.sprintf {|"kid":%S|} kb.rsa_kid in
  let claims = Yojson.Safe.to_string standard_claims in
  let body = String.sub claims 1 (String.length claims - 2) in
  let token ?(header = {|"alg":"RS256",|} ^ kid) ?(payload = body) () =
    sign_rs256_raw ~key:kb.rsa_priv
      ~header:("{" ^ header ^ "}")
      ~payload:("{" ^ payload ^ "}")
  in
  check_accepted "no repeated member" (verify jwks (token ()));
  let repeated part =
    Error
      (Jwk_verify.Malformed_jwt
         (Printf.sprintf "The %s repeats a JSON member" part))
  in
  let header label members =
    check_outcome ("header " ^ label) (repeated "header")
      (verify jwks (token ~header:members ()))
  in
  List.iter
    (fun pair -> header "kid and null" ({|"alg":"RS256",|} ^ pair))
    (both_orders kid {|"kid":null|});
  List.iter
    (fun pair -> header "two kids" ({|"alg":"RS256",|} ^ pair))
    (both_orders kid {|"kid":"other"|});
  List.iter
    (fun pair -> header "two algs" (pair ^ "," ^ kid))
    (both_orders {|"alg":"RS256"|} {|"alg":"ES384"|}
    @ both_orders {|"alg":"RS256"|} {|"alg":"none"|});
  header "escaped name" ({|"alg":"RS256","k\u0069d":"other",|} ^ kid);
  header "same value twice" ({|"alg":"RS256",|} ^ kid ^ "," ^ kid);
  header "unused member" ({|"alg":"RS256","x":1,"x":1,|} ^ kid);
  List.iter
    (fun (name, value, other) ->
      let rest =
        match standard_claims with
        | `Assoc fields -> (
            match
              Yojson.Safe.to_string (`Assoc (List.remove_assoc name fields))
            with
            | s -> String.sub s 1 (String.length s - 2))
        | _ -> assert false
      in
      List.iter
        (fun pair ->
          check_outcome ("payload " ^ name) (repeated "payload")
            (verify jwks (token ~payload:(pair ^ "," ^ rest) ())))
        (both_orders
           (Printf.sprintf "%S:%s" name value)
           (Printf.sprintf "%S:%s" name other)))
    [
      ("sub", {|"sub-policy"|}, {|"someone-else"|});
      ("aud", {|"client-abc"|}, {|"other-client"|});
      ("email", {|"a@camavel.test"|}, {|"b@camavel.test"|});
    ]

let with_repeated name value = function
  | `Assoc fields ->
      [ `Assoc ((name, value) :: fields); `Assoc (fields @ [ (name, value) ]) ]
  | other -> [ other ]

let test_repeated_key_members () =
  let kb = Oauth_mock_server.generate_keys () in
  let rsa, p256 =
    match Oauth_mock_server.jwks_of_bundle kb with
    | rsa :: p256 :: _ -> (rsa, p256)
    | _ -> Alcotest.fail "expected keys"
  in
  List.iter
    (fun (name, value) ->
      List.iter
        (fun bad ->
          let jwks = parse_keys [ bad; p256 ] in
          Alcotest.(check int)
            ("key with two " ^ name ^ " members is skipped")
            1 (List.length jwks))
        (with_repeated name value rsa))
    [
      ("use", `String "enc");
      ("kid", `String "other");
      ("kid", `Null);
      ("alg", `String "ES256");
      ("kty", `String "EC");
      ("n", `String "AQAB");
    ];
  List.iter
    (fun bad ->
      Alcotest.(check int)
        "key that repeats an unused member is skipped" 0
        (List.length (parse_keys [ bad ])))
    (with_repeated "x-note" (`Int 1) (with_field "x-note" (`Int 1) rsa));
  (* One extra member is fine when it is not repeated. *)
  Alcotest.(check int)
    "an extra member is accepted" 1
    (List.length (parse_keys [ with_field "x-note" (`Int 1) rsa ]));
  let keys = ("keys", `List [ rsa ]) in
  List.iter
    (fun (label, fields) ->
      Alcotest.(check bool)
        label true
        (Result.is_error (Jwk_verify.parse_jwks_json (`Assoc fields))))
    [
      ("keys, then null", [ keys; ("keys", `Null) ]);
      ("null, then keys", [ ("keys", `Null); keys ]);
      ("keys twice", [ keys; keys ]);
      ("another member twice", [ ("x", `Int 1); keys; ("x", `Int 1) ]);
    ]

let test_key_ops_consistency () =
  let kb = Oauth_mock_server.generate_keys () in
  let rsa = List.hd (Oauth_mock_server.jwks_of_bundle kb) in
  let count ~use names =
    let key = if use then rsa else without_field "use" rsa in
    let ops = `List (List.map (fun op -> `String op) names) in
    List.length (parse_keys [ with_field "key_ops" ops key ])
  in
  let check label expected ~use names =
    Alcotest.(check int)
      (Printf.sprintf "%s: [%s]" label (String.concat " " names))
      expected (count ~use names)
  in
  List.iter
    (fun use ->
      List.iter
        (check "repeated operation" 0 ~use)
        [
          [ "verify"; "verify" ];
          [ "sign"; "verify"; "sign" ];
          [ "x-custom"; "verify"; "x-custom" ];
        ];
      List.iter (check "accepted" 1 ~use)
        [
          [ "verify" ];
          [ "sign"; "verify" ];
          [ "verify"; "sign" ];
          [ "verify"; "x-custom" ];
        ])
    [ true; false ];
  List.iter
    (fun op ->
      check "contradicts use sig" 0 ~use:true [ "verify"; op ];
      check "contradicts use sig" 0 ~use:true [ op; "verify" ];
      (* Without "use" there is nothing to contradict. *)
      check "no use" 1 ~use:false [ "verify"; op ])
    [ "encrypt"; "decrypt"; "wrapKey"; "unwrapKey"; "deriveKey"; "deriveBits" ]

(* [jwk] is a public type, so the parser may not have checked a key. *)
let test_declared_alg_of_a_record () =
  let kb = Oauth_mock_server.generate_keys () in
  let key = `Rsa (Mirage_crypto_pk.Rsa.pub_of_priv kb.rsa_priv) in
  let kid = Some kb.rsa_kid in
  let tok =
    Oauth_mock_server.sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid
      standard_claims
  in
  List.iter
    (fun alg ->
      check_accepted "declared RS256 or nothing"
        (verify [ { Jwk_verify.kid; alg; key } ] tok))
    [ None; Some Jwk_verify.RS256 ];
  List.iter
    (fun alg ->
      check_outcome "declared for another algorithm"
        (Error Jwk_verify.Invalid_signature)
        (verify [ { Jwk_verify.kid; alg = Some alg; key } ] tok))
    [ Jwk_verify.PS256; ES256; ES384; EdDSA; ML_DSA_44; ML_DSA_65; ML_DSA_87 ]

(* ------------------------------------------------------------------ *)
(* Suite: PS256 and the Ed25519 name                                   *)
(* ------------------------------------------------------------------ *)

let test_rsa_published_vectors () =
  let open Yojson.Safe.Util in
  let file = Yojson.Safe.from_file "rsa_wycheproof.json" in
  let checked = ref 0 and accepted = Hashtbl.create 2 in
  List.iter
    (fun group ->
      let text name = group |> member name |> to_string in
      let name = text "alg" in
      let alg, other =
        match name with
        | "PS256" -> (Jwk_verify.PS256, Jwk_verify.RS256)
        | "RS256" -> (RS256, PS256)
        | other -> Alcotest.fail ("unexpected algorithm " ^ other)
      in
      let key =
        match
          parse_keys
            [
              `Assoc
                [
                  ("kty", `String "RSA");
                  ("n", member "n" group);
                  ("e", member "e" group);
                ];
            ]
        with
        | [ key ] -> key
        | _ -> Alcotest.fail "expected one RSA key"
      in
      (* The result in the file is for the parameters of the group. *)
      let parameters_fit =
        text "sha" = "SHA-256"
        && (alg = RS256
           || text "mgfSha" = "SHA-256"
              && group |> member "sLen" |> to_int = 32)
      in
      List.iter
        (function
          | `List [ `Int id; `String msg; `String signature; `String result ] ->
              incr checked;
              let label = Printf.sprintf "%s tcId %d as" (text "file") id in
              let verify alg =
                Jwk_verify.For_tests.verify_signature ~alg
                  ~signing_input:(hex_decode msg)
                  ~signature:(hex_decode signature) key
              in
              let valid = parameters_fit && result = "valid" in
              Alcotest.(check bool) (label ^ " " ^ name) valid (verify alg);
              (* Some vectors that are invalid for PSS are PKCS #1 v1.5
                 signatures, so only valid ones must fail here. *)
              if valid then (
                Hashtbl.replace accepted name
                  (1 + Option.value ~default:0 (Hashtbl.find_opt accepted name));
                Alcotest.(check bool)
                  (label ^ " the other RSA algorithm")
                  false (verify other))
          | _ -> Alcotest.fail "malformed vector file")
        (group |> member "tests" |> to_list))
    (file |> member "groups" |> to_list);
  Alcotest.(check int)
    "all vectors checked"
    (file |> member "numberOfTests" |> to_int)
    !checked;
  Alcotest.(check (pair int int))
    "valid PS256 and RS256 vectors" (190, 15)
    (Hashtbl.find accepted "PS256", Hashtbl.find accepted "RS256")

let test_ps256_rejections () =
  let open Oauth_mock_server in
  let kb = generate_keys () in
  let key = kb.rsa_priv and kid = "shared" in
  let pub = Mirage_crypto_pk.Rsa.pub_of_priv key in
  let declared alg = rsa_jwk ~alg ~kid pub and untyped = rsa_jwk ~kid pub in
  let ps256 = sign_ps256 ~key ~kid standard_claims in
  let rs256 = sign_rs256 ~key ~kid standard_claims in
  let only alg = policy_of [ alg ] in
  let both = policy_of [ Jwk_verify.RS256; PS256 ] in
  let check ?(policy = only Jwk_verify.PS256) label keys tok expected =
    let actual = verify ~policy (parse_keys keys) tok in
    match expected with
    | `Accepted -> check_accepted label actual
    | `Refused ->
        check_outcome label (Error Jwk_verify.Invalid_signature) actual
  in
  check "PS256, key without alg" [ untyped ] ps256 `Accepted;
  check "RS256, key without alg" [ untyped ] rs256 `Accepted
    ~policy:(only Jwk_verify.RS256);
  check "PS256, key for PS256" [ declared "PS256" ] ps256 `Accepted ~policy:both;
  check "RS256, key for RS256" [ declared "RS256" ] rs256 `Accepted ~policy:both;
  check "PS256, key for RS256" [ declared "RS256" ] ps256 `Refused ~policy:both;
  check "RS256, key for PS256" [ declared "PS256" ] rs256 `Refused ~policy:both;
  List.iter
    (fun (label, jwk) ->
      let check_header alg tok =
        List.iter
          (fun policy -> check ~policy label [ jwk ] tok `Refused)
          [ only alg; both ]
      in
      check_header Jwk_verify.PS256
        (sign_rs256 ~alg:"PS256" ~key ~kid standard_claims);
      check_header Jwk_verify.RS256
        (sign_ps256 ~alg:"RS256" ~key ~kid standard_claims))
    [
      ("signature of the other format, key without alg", untyped);
      ("signature of the other format, key for RS256", declared "RS256");
      ("signature of the other format, key for PS256", declared "PS256");
    ];
  (* Encoding. A 2048-bit key leaves room for at most 222 bytes of salt. *)
  List.iter
    (fun slen ->
      check
        (Printf.sprintf "salt of %d bytes" slen)
        [ untyped ]
        (sign_ps256 ~slen ~key ~kid standard_claims)
        (if slen = 32 then `Accepted else `Refused))
    [ 0; 20; 31; 32; 33; 48; 64; 222 ];
  List.iter
    (fun (label, encode) ->
      check label [ untyped ]
        (sign_ps256 ~encode ~key ~kid standard_claims)
        `Refused)
    [
      ("truncated signature", fun s -> String.sub s 0 255);
      ("trailing byte", fun s -> s ^ "\x00");
      ("leading byte", fun s -> "\x00" ^ s);
      ("zero signature", fun _ -> String.make 256 '\x00');
      ("one", fun _ -> String.make 255 '\x00' ^ "\x01");
      ("largest value", fun _ -> String.make 256 '\xff');
    ];
  (* Wrong key or changed content *)
  let other = Mirage_crypto_pk.Rsa.generate ~bits:2048 () in
  check "another key with the same kid" [ untyped ]
    (sign_ps256 ~key:other ~kid standard_claims)
    `Refused;
  (match String.split_on_char '.' ps256 with
  | [ h; _; s ] ->
      check "changed payload" [ untyped ]
        (String.concat "."
           [ h; b64url {|{"iss":"https://idp.camavel.test"}|}; s ])
        `Refused
  | _ -> Alcotest.fail "expected three JWT parts");
  (* Keys of another type *)
  let all = parse_keys (jwks_of_bundle kb) in
  let refused label tok =
    check_outcome label (Error Jwk_verify.Invalid_signature)
      (verify ~policy:every_algorithm all tok)
  in
  List.iter
    (fun kid ->
      refused ("PS256 header, " ^ kid) (sign_ps256 ~key ~kid standard_claims))
    [ kb.ec_kid; kb.p384_kid; kb.ed_kid ];
  List.iter
    (fun alg ->
      refused
        (alg ^ " header, PSS signature")
        (sign_ps256 ~alg ~key:kb.pss_priv ~kid:kb.pss_kid standard_claims))
    [ "ES256"; "ES384"; "EdDSA"; "Ed25519" ]

let big_endian ~size z =
  let bits = Z.to_bits z in
  String.init size (fun i ->
      let j = size - 1 - i in
      if j < String.length bits then bits.[j] else '\x00')

(* With a 2049-bit modulus the signature is a byte longer than the encoded
   message, so the RSA result can be too large for it. *)
let test_pss_result_width () =
  ignore (Oauth_mock_server.generate_keys ());
  let limit = Z.(shift_left one 2048) in
  (* A modulus far above the limit, so that the loop below ends quickly. *)
  let rec generate () =
    let key = Mirage_crypto_pk.Rsa.generate ~bits:2049 () in
    if Z.(gt key.n (limit + shift_left one 2047)) then key else generate ()
  in
  let key = generate () in
  let pub = Mirage_crypto_pk.Rsa.pub_of_priv key in
  let message = "signing input" in
  let module Pss = Mirage_crypto_pk.Rsa.PSS (Digestif.SHA256) in
  let sign_raw encoded = big_endian ~size:257 Z.(powm encoded key.d key.n) in
  let rec encoded_message suitable =
    let signature = Pss.sign ~key (`Message message) in
    let value =
      String.fold_left
        (fun acc c -> Z.(add (shift_left acc 8) (of_int (Char.code c))))
        Z.zero signature
    in
    let encoded = Z.(powm value pub.e pub.n) in
    if suitable encoded then encoded else encoded_message suitable
  in
  let verify signature =
    Jwk_verify.For_tests.verify_signature ~alg:Jwk_verify.PS256
      ~signing_input:message ~signature
      { kid = None; alg = None; key = `Rsa pub }
  in
  (* The widest value that fits has all 2048 bits. *)
  let signature = sign_raw (encoded_message (fun e -> Z.numbits e = 2048)) in
  Alcotest.(check bool) "a full encoded message" true (verify signature);
  let encoded = encoded_message (fun e -> Z.(lt (e + limit) pub.n)) in
  Alcotest.(check bool) "a smaller one" true (verify (sign_raw encoded));
  Alcotest.(check bool)
    "the same bytes after a leading 1" false
    (verify (sign_raw Z.(encoded + limit)));
  Alcotest.(check bool)
    "without the first byte" false
    (verify (String.sub signature 1 256));
  Alcotest.(check bool) "with one more byte" false (verify ("\x00" ^ signature))

(* mirage-crypto-pk before 2.3.0 raises for 0 and 1 instead of refusing them. *)
let test_small_rsa_signatures () =
  let kb = Oauth_mock_server.generate_keys () in
  let pub = Mirage_crypto_pk.Rsa.pub_of_priv kb.rsa_priv in
  List.iter
    (fun (alg, name) ->
      List.iter
        (fun value ->
          Alcotest.(check bool)
            (Printf.sprintf "%s signature %d" name value)
            false
            (Jwk_verify.For_tests.verify_signature ~alg ~signing_input:"input"
               ~signature:(big_endian ~size:256 (Z.of_int value))
               { kid = None; alg = None; key = `Rsa pub }))
        [ 0; 1; 2 ])
    [ (Jwk_verify.RS256, "RS256"); (PS256, "PS256") ]

let no_alg_reason =
  "RSA key without an alg, but the policy allows RS256 and PS256"

let two_algs_reason = "RSA key published for more than one algorithm"

let test_one_algorithm_for_each_rsa_key () =
  let open Oauth_mock_server in
  let kb = generate_keys () in
  let pub = Mirage_crypto_pk.Rsa.pub_of_priv in
  let jwk ?alg kid key = rsa_jwk ?alg ~kid (pub key) in
  let rs256 kid = sign_rs256 ~key:kb.rsa_priv ~kid standard_claims in
  let ps256 ?(key = kb.rsa_priv) kid = sign_ps256 ~key ~kid standard_claims in
  let both = policy_of [ Jwk_verify.RS256; PS256 ] in
  (* [usable] are the key IDs that stay, and [reasons] belong to the others. *)
  let check label ?(policy = both) keys ~usable ~reasons tokens =
    let set =
      Result.get_ok
        (Jwk_verify.Key_set.of_json (`Assoc [ ("keys", `List keys) ]))
    in
    let limited = Jwk_verify.Key_set.for_policy policy set in
    Alcotest.(check (list (option string)))
      (label ^ ": usable")
      (List.map Option.some usable)
      (List.map (fun (k : Jwk_verify.jwk) -> k.kid) limited.usable);
    Alcotest.(check (list (pair (option string) string)))
      (label ^ ": skipped")
      (List.map (fun (kid, reason) -> (Some kid, reason)) reasons)
      (List.map
         (fun (s : Jwk_verify.Key_set.skipped) -> (s.kid, s.reason))
         limited.skipped);
    (* The records go straight to the verifier here, which must decide alike. *)
    List.iter
      (fun (name, tok, accepted) ->
        let label = label ^ ": " ^ name in
        let actual = verify ~policy set.usable tok in
        if accepted then check_accepted label actual
        else check_outcome label (Error Jwk_verify.Invalid_signature) actual)
      tokens
  in
  check "no alg"
    [ jwk "a" kb.rsa_priv ]
    ~usable:[]
    ~reasons:[ ("a", no_alg_reason) ]
    [ ("RS256", rs256 "a", false); ("PS256", ps256 "a", false) ];
  List.iter
    (fun (first, second) ->
      check "one key, two IDs"
        [ jwk ~alg:first "a" kb.rsa_priv; jwk ~alg:second "b" kb.rsa_priv ]
        ~usable:[]
        ~reasons:[ ("a", two_algs_reason); ("b", two_algs_reason) ]
        [
          ("RS256 a", rs256 "a", false);
          ("RS256 b", rs256 "b", false);
          ("PS256 a", ps256 "a", false);
          ("PS256 b", ps256 "b", false);
        ];
      check "one key, one ID"
        [ jwk ~alg:first "a" kb.rsa_priv; jwk ~alg:second "a" kb.rsa_priv ]
        ~usable:[]
        ~reasons:[ ("a", two_algs_reason); ("a", two_algs_reason) ]
        [ ("RS256", rs256 "a", false); ("PS256", ps256 "a", false) ])
    [ ("RS256", "PS256"); ("PS256", "RS256") ];
  (* Another entry of the same key that does not name an algorithm does not
     conflict. It is skipped alone. *)
  check "declared once"
    [ jwk ~alg:"PS256" "a" kb.rsa_priv; jwk "b" kb.rsa_priv ]
    ~usable:[ "a" ]
    ~reasons:[ ("b", no_alg_reason) ]
    [ ("PS256 a", ps256 "a", true); ("PS256 b", ps256 "b", false) ];
  check "declared twice alike"
    [ jwk ~alg:"RS256" "a" kb.rsa_priv; jwk ~alg:"RS256" "b" kb.rsa_priv ]
    ~usable:[ "a"; "b" ] ~reasons:[]
    [ ("RS256 a", rs256 "a", true); ("RS256 b", rs256 "b", true) ];
  (* An entry that cannot verify is skipped first, so it does not conflict. *)
  List.iter
    (fun (field, value, reason) ->
      check
        ("the other entry has " ^ field)
        [
          jwk ~alg:"RS256" "a" kb.rsa_priv;
          jwk ~alg:"PS256" "b" kb.rsa_priv |> with_field field value;
        ]
        ~usable:[ "a" ]
        ~reasons:[ ("b", reason) ]
        [ ("RS256 a", rs256 "a", true); ("PS256 a", ps256 "a", false) ])
    [
      ("use", `String "enc", "key with a use other than sig");
      ("key_ops", `List [ `String "sign" ], "key with unsuitable key_ops");
    ];
  (* Separate keys are the supported way to change the algorithm. *)
  List.iter
    (fun second ->
      check "two keys"
        [
          jwk ~alg:"RS256" "a" kb.rsa_priv; jwk ~alg:"PS256" second kb.pss_priv;
        ]
        ~usable:[ "a"; second ] ~reasons:[]
        [
          ("RS256", rs256 "a", true);
          ("PS256", ps256 ~key:kb.pss_priv second, true);
        ])
    [ "b"; "a" ];
  (* A policy with one RSA algorithm binds every key by itself. *)
  List.iter
    (fun (label, policy, allowed_rs256) ->
      let tokens kid =
        if allowed_rs256 then [ ("RS256", rs256 kid, true) ]
        else [ ("PS256", ps256 kid, true) ]
      in
      check (label ^ ", no alg") ~policy
        [ jwk "a" kb.rsa_priv ]
        ~usable:[ "a" ] ~reasons:[] (tokens "a");
      check
        (label ^ ", one key for both")
        ~policy
        [ jwk ~alg:"RS256" "a" kb.rsa_priv; jwk ~alg:"PS256" "b" kb.rsa_priv ]
        ~usable:[ "a"; "b" ] ~reasons:[]
        (tokens (if allowed_rs256 then "a" else "b")))
    [
      ("default policy", Jwk_verify.Policy.default, true);
      ("RS256 policy", policy_of [ Jwk_verify.RS256 ], true);
      ("PS256 policy", policy_of [ Jwk_verify.PS256; ES256 ], false);
    ]

let test_audiences () =
  let open Oauth_mock_server in
  let kb = generate_keys () in
  let jwks =
    Result.get_ok (Jwk_verify.parse_jwks_json (jwks_json_of_keys [ kb ]))
  in
  let token aud azp =
    sign_rs256 ~key:kb.rsa_priv ~kid:kb.rsa_kid
      (standard_claims |> with_field "aud" aud
      |>
      match azp with
      | None -> Fun.id
      | Some azp -> with_field "azp" (`String azp))
  in
  let own = `String "client-abc" and other name = `String name in
  let ours = Some "client-abc" in
  let wrong_azp actual =
    Error (Jwk_verify.Azp_mismatch { expected = "client-abc"; actual })
  in
  let missing actual =
    Error (Jwk_verify.Audience_mismatch { expected = "client-abc"; actual })
  in
  let untrusted = Error Jwk_verify.Untrusted_audience in
  let check label ?(trusted = []) aud azp expected =
    let actual =
      verify jwks (token aud azp)
        ?trusted_audiences:(if trusted = [] then None else Some trusted)
    in
    match expected with
    | `Accepted -> check_accepted label actual
    | `Refused expected -> check_outcome label expected actual
  in
  (* One audience works as before, with and without the setting. *)
  List.iter
    (fun trusted ->
      check "one" ~trusted own None `Accepted;
      check "one in a list" ~trusted (`List [ own ]) None `Accepted;
      check "one with azp" ~trusted own ours `Accepted;
      check "one with another azp" ~trusted own (Some "api")
        (`Refused (wrong_azp (Some "api")));
      check "only a trusted one" ~trusted (other "api") None
        (`Refused (missing [ "api" ]));
      check "an empty list" ~trusted (`List []) ours (`Refused (missing [])))
    [ []; [ "api" ] ];
  let two = `List [ own; other "api" ] in
  check "two, not listed" two ours (`Refused untrusted);
  (* These were refused before the setting existed, and keep their error. *)
  check "two, not listed, no azp" two None (`Refused (wrong_azp None));
  check "two, not listed, another azp" two (Some "api")
    (`Refused (wrong_azp (Some "api")));
  check "two, listed" ~trusted:[ "api" ] two ours `Accepted;
  check "two, other order" ~trusted:[ "api" ]
    (`List [ other "api"; own ])
    ours `Accepted;
  check "two, listed, no azp" ~trusted:[ "api" ] two None
    (`Refused (wrong_azp None));
  check "two, listed, another azp" ~trusted:[ "api" ] two (Some "api")
    (`Refused (wrong_azp (Some "api")));
  check "three, one not listed" ~trusted:[ "api" ]
    (`List [ own; other "api"; other "app" ])
    ours (`Refused untrusted);
  check "three, all listed" ~trusted:[ "app"; "api" ]
    (`List [ own; other "api"; other "app" ])
    ours `Accepted;
  List.iter
    (fun name ->
      check
        (Printf.sprintf "not exactly the listed one: %S" name)
        ~trusted:[ "api" ]
        (`List [ own; other name ])
        ours (`Refused untrusted))
    [ "API"; " api"; "api "; "ap"; "api2"; "" ];
  let message = outcome untrusted in
  List.iter
    (fun part ->
      Alcotest.(check bool)
        ("the refusal names " ^ part)
        true
        (contains_sub ~haystack:message ~needle:part))
    [ "untrusted audience"; "trusted_audiences"; "OAUTH_GOOGLE_TRUSTED_AUD" ]

let test_trusted_audience_settings () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let client_secret = Result.get_ok (Camavel.Secret.of_nonempty_token "s3") in
  let redirect_uri = Uri.of_string "https://app.test/callback" in
  let google trusted_audiences =
    Provider.google ~client_id:"id" ~client_secret ~redirect_uri
      ~trusted_audiences ()
  in
  let settings = function
    | Ok (config : Provider.config) ->
        String.concat "|" ("ok" :: config.trusted_audiences)
    | Error message -> message
  in
  let text = Alcotest.(check string) in
  text "default" "ok"
    (settings (Provider.google ~client_id:"id" ~client_secret ~redirect_uri ()));
  text "github" "ok"
    (settings (Provider.github ~client_id:"id" ~client_secret ~redirect_uri ()));
  text "two" "ok|a|b" (settings (google [ "a"; "b" ]));
  let empty = "trusted_audiences has an empty entry" in
  let repeated = "trusted_audiences repeats an entry" in
  let valid = Result.get_ok (google []) in
  List.iter
    (fun (trusted_audiences, message) ->
      text message message (settings (google trusted_audiences));
      text
        (message ^ ", before the discovery request")
        message
        (settings
           (Provider.oidc_discover ~net ~clock ~name:"audiences"
              ~issuer:"https://idp.invalid" ~client_id:"id" ~client_secret
              ~redirect_uri ~trusted_audiences ()));
      match
        Oauth_client.create ~net ~clock { valid with trusted_audiences }
      with
      | (_ : Oauth_client.t) -> Alcotest.fail (message ^ ": expected a refusal")
      | exception Invalid_argument actual ->
          text (message ^ ", record") ("Oauth_client.create: " ^ message) actual)
    [ ([ "" ], empty); ([ "a"; " " ], empty); ([ "a"; "b"; "a" ], repeated) ];
  (match
     Oauth_client.create ~net ~clock
       { valid with trusted_audiences = [ "a" ]; require_oidc_id_token = false }
   with
  | (_ : Oauth_client.t) -> Alcotest.fail "an ignored list must be refused"
  | exception Invalid_argument actual ->
      text "ignored list"
        "Oauth_client.create: trusted_audiences has no effect when \
         require_oidc_id_token is false"
        actual);
  let decode decoder prefix value =
    Camavel.Config.Source.of_assoc
      ([
         (prefix ^ "_CLIENT_ID", "id");
         (prefix ^ "_CLIENT_SECRET", "s3");
         (prefix ^ "_REDIRECT_URI", "https://app.test/callback");
       ]
      @
      match value with
      | None -> []
      | Some value -> [ (prefix ^ "_TRUSTED_AUDIENCES", value) ])
    |> decoder
    |> function
    | Ok config -> settings (Ok config)
    | Error [ (issue : Camavel.Config.Boot_error.issue) ] ->
        issue.key ^ ": " ^ issue.message
    | Error _ -> Alcotest.fail "expected one issue"
  in
  let google = decode Provider.decode_google "OAUTH_GOOGLE" in
  let refused problem =
    "OAUTH_GOOGLE_TRUSTED_AUDIENCES: OAUTH_GOOGLE_TRUSTED_AUDIENCES " ^ problem
    ^ ". Use a comma-separated list, or remove the variable"
  in
  List.iter
    (fun (value, expected) ->
      text
        (Option.fold ~none:"not set" ~some:(Printf.sprintf "%S") value)
        expected (google value))
    [
      (None, "ok");
      (Some "api", "ok|api");
      (Some " api , https://b.test/x ", "ok|api|https://b.test/x");
      (Some "", refused "is blank");
      (Some "  ", refused "is blank");
      (Some "api,", refused "has an empty entry");
      (Some "api, ,b", refused "has an empty entry");
      (Some "api,b, api", refused "repeats an entry");
    ];
  let github = decode Provider.decode_github "OAUTH_GITHUB" in
  text "github, not set" "ok" (github None);
  List.iter
    (fun value ->
      text "github"
        "OAUTH_GITHUB_TRUSTED_AUDIENCES: OAUTH_GITHUB_TRUSTED_AUDIENCES has no \
         effect, because GitHub sign-in does not use ID tokens. Remove the \
         variable"
        (github (Some value)))
    [ "api"; "" ];
  Alcotest.(check (result (list string) reject))
    "another provider"
    (Ok [ "a"; "b" ])
    (Provider.decode_trusted_audiences ~key:"OAUTH_OKTA_TRUSTED_AUDIENCES"
       (Camavel.Config.Source.of_assoc
          [ ("OAUTH_OKTA_TRUSTED_AUDIENCES", "a,b") ]))

(* RFC 7517 section 4.5 asks for distinct key IDs, but does not require them. *)
let test_keys_with_one_kid () =
  let open Oauth_mock_server in
  let kb = generate_keys () and other = generate_keys () in
  let rename kid = function
    | `Assoc _ as jwk -> with_field "kid" (`String kid) jwk
    | other -> other
  in
  let key_of bundle kty crv =
    List.find
      (fun jwk ->
        let has name value = Yojson.Safe.Util.member name jwk = `String value in
        has "kty" kty && (crv = "" || has "crv" crv))
      (jwks_of_bundle bundle)
  in
  let parse jwks =
    Result.get_ok (Jwk_verify.parse_jwks_json (`Assoc [ ("keys", `List jwks) ]))
  in
  let claims = standard_claims in
  let own_rsa = key_of kb "RSA" "" and other_rsa = key_of other "RSA" "" in
  let check label jwks tok expected =
    List.iter
      (fun jwks ->
        let actual = verify (parse (List.map (rename "same") jwks)) tok in
        if expected then check_accepted label actual
        else check_outcome label (Error Jwk_verify.Invalid_signature) actual)
      [ jwks; List.rev jwks ]
  in
  let rs256 key = sign_rs256 ~key ~kid:"same" claims in
  check "two RSA keys" [ own_rsa; other_rsa ] (rs256 kb.rsa_priv) true;
  check "the other RSA key" [ own_rsa; other_rsa ] (rs256 other.rsa_priv) true;
  check "a key that is not published" [ own_rsa; other_rsa ] (rs256 kb.pss_priv)
    false;
  let every_type =
    [
      own_rsa;
      key_of kb "EC" "P-256";
      key_of kb "EC" "P-384";
      key_of kb "OKP" "Ed25519";
    ]
  in
  List.iter
    (fun (name, tok) -> check name every_type tok true)
    [
      ("RS256 among all types", rs256 kb.rsa_priv);
      ("ES256 among all types", sign_es256 ~key:kb.ec_priv ~kid:"same" claims);
      ("ES384 among all types", sign_es384 ~key:kb.p384_priv ~kid:"same" claims);
      ("EdDSA among all types", sign_eddsa ~key:kb.ed_priv ~kid:"same" claims);
    ];
  (* A key under another ID is not tried, also when its signature is right. *)
  check_outcome "another ID" (Error Jwk_verify.Invalid_signature)
    (verify
       (parse [ rename "same" other_rsa; rename "another" own_rsa ])
       (rs256 kb.rsa_priv));
  (* At most four keys that fit are tried, in the order of the key set. *)
  let own = key_of kb "EC" "P-256" in
  let others =
    List.init 4 (fun _ ->
        let _, pub = Mirage_crypto_ec.P256.Dsa.generate () in
        let raw = Mirage_crypto_ec.P256.Dsa.pub_to_octets pub in
        own
        |> with_field "x" (`String (b64url (String.sub raw 1 32)))
        |> with_field "y" (`String (b64url (String.sub raw 33 32))))
  in
  let three = List.tl others in
  let signed kid = sign_es256 ~key:kb.ec_priv ~kid claims in
  let same jwks = parse (List.map (rename "same") jwks) in
  check_accepted "the fourth key"
    (verify (same (three @ [ own ])) (signed "same"));
  check_outcome "the fifth key" (Error Jwk_verify.Invalid_signature)
    (verify (same (others @ [ own ])) (signed "same"));
  let without_alg = function
    | `Assoc fields -> `Assoc (List.remove_assoc "alg" fields)
    | jwk -> jwk
  in
  let not_counted =
    List.map (with_field "use" (`String "enc")) others
    @ List.map (with_field "alg" (`String "ES384")) others
    @ List.init 4 (fun _ -> without_alg own_rsa)
    @ List.init 4 (fun _ -> without_alg (key_of kb "EC" "P-384"))
  in
  check_accepted "keys that do not fit are not counted"
    (verify (same (not_counted @ three @ [ own ])) (signed "same"));
  check_accepted "keys with another ID are not counted"
    (verify
       (parse (List.map (rename "another") others @ [ rename "same" own ]))
       (signed "same"));
  let both = policy_of [ Jwk_verify.RS256; PS256; ES256 ] in
  check_accepted "RSA keys that the policy excludes are not counted"
    (verify ~policy:both
       (same (List.init 4 (fun _ -> without_alg own_rsa) @ [ other_rsa ]))
       (rs256 other.rsa_priv));
  check_accepted "RSA keys for another algorithm are not counted"
    (verify
       (same
          (List.init 4 (fun _ -> with_field "alg" (`String "PS256") own_rsa)
          @ [ other_rsa ]))
       (rs256 other.rsa_priv));
  let header = b64url {|{"alg":"ES256"}|} in
  let signing_input = header ^ "." ^ b64url (Yojson.Safe.to_string claims) in
  let r, s =
    Mirage_crypto_ec.P256.Dsa.sign ~key:kb.ec_priv
      Digestif.SHA256.(digest_string signing_input |> to_raw_string)
  in
  check_accepted "a token without a key ID is tried with every key that fits"
    (verify (same (others @ [ own ])) (signing_input ^ "." ^ b64url (r ^ s)))

let test_ed25519_name () =
  let open Oauth_mock_server in
  let kb = generate_keys () in
  let kid = kb.ed_kid in
  let ed = List.nth (jwks_of_bundle kb) 3 in
  let sign alg = sign_eddsa ~alg ~key:kb.ed_priv ~kid standard_claims in
  let names = [ "EdDSA"; "Ed25519" ] in
  let key_forms =
    ("a key without alg", without_field "alg" ed)
    :: List.map
         (fun name -> ("a key for " ^ name, with_field "alg" (`String name) ed))
         names
  in
  List.iter
    (fun (key_label, jwk) ->
      let jwks = parse_keys [ jwk ] in
      List.iter
        (fun name ->
          let label = name ^ " token, " ^ key_label in
          check_accepted label (verify jwks (sign name));
          check_accepted (label ^ ", EdDSA policy")
            (verify ~policy:(policy_of [ Jwk_verify.EdDSA ]) jwks (sign name));
          (* The error repeats the name in the token. *)
          check_outcome
            (label ^ ", policy without EdDSA")
            (Error (Jwk_verify.Forbidden_algorithm name))
            (verify
               ~policy:(policy_of [ Jwk_verify.RS256; PS256; ES256; ES384 ])
               jwks (sign name)))
        names)
    key_forms;
  let all = parse_keys (jwks_of_bundle kb) in
  let refused label tok =
    check_outcome label (Error Jwk_verify.Invalid_signature)
      (verify ~policy:every_algorithm all tok)
  in
  List.iter
    (fun kid ->
      refused ("Ed25519 header, " ^ kid)
        (sign_eddsa ~alg:"Ed25519" ~key:kb.ed_priv ~kid standard_claims))
    [ kb.rsa_kid; kb.pss_kid; kb.ec_kid; kb.p384_kid ];
  let other, _ = Mirage_crypto_ec.Ed25519.generate () in
  refused "another Ed25519 key with the same kid"
    (sign_eddsa ~alg:"Ed25519" ~key:other ~kid standard_claims)

(* ------------------------------------------------------------------ *)
(* Suite: ML-DSA through an external verifier                          *)
(* ------------------------------------------------------------------ *)

(* NOT a signature scheme: anyone can compute this value. It has the length of an
   ML-DSA signature and depends on the key and the message, which is enough to
   test what Camavel passes to a verifier and what it does with the answer. *)
let fake_signature ~size ~public_key ~message =
  let block i =
    Digestif.SHA256.(
      digest_string (Printf.sprintf "%d:%s:%s" i public_key message)
      |> to_raw_string)
  in
  String.sub (String.concat "" (List.init ((size / 32) + 1) block)) 0 size

type ml_dsa = {
  alg : Jwk_verify.alg;
  name : string;
  key_size : int;
  signature_size : int;
}

let ml_dsa_44, ml_dsa_65, ml_dsa_87 =
  ( {
      alg = ML_DSA_44;
      name = "ML-DSA-44";
      key_size = 1312;
      signature_size = 2420;
    },
    {
      alg = ML_DSA_65;
      name = "ML-DSA-65";
      key_size = 1952;
      signature_size = 3309;
    },
    {
      alg = ML_DSA_87;
      name = "ML-DSA-87";
      key_size = 2592;
      signature_size = 4627;
    } )

let every_ml_dsa = [ ml_dsa_44; ml_dsa_65; ml_dsa_87 ]
let ml_dsa_policy = policy_of (List.map (fun p -> p.alg) every_ml_dsa)

let external_verifier name verify =
  Result.get_ok (Jwk_verify.External_verifier.make ~alg:name ~verify)

(* The calls in order, and a verifier that checks [fake_signature]. *)
let recording_verifier p =
  let calls = ref [] in
  let verify ~public_key ~signature ~message =
    calls := !calls @ [ (public_key, signature, message) ];
    String.equal signature
      (fake_signature ~size:p.signature_size ~public_key ~message)
  in
  (calls, external_verifier p.name verify)

let ml_dsa_public_key ?(fill = '\x07') p = String.make p.key_size fill

let akp_jwk ?(kid = "akp") ?public_key p =
  let public_key = Option.value ~default:(ml_dsa_public_key p) public_key in
  `Assoc
    [
      ("kty", `String "AKP");
      ("alg", `String p.name);
      ("kid", `String kid);
      ("pub", `String (Oauth_mock_server.b64url public_key));
    ]

let ml_dsa_token ?(kid = Some "akp") ?(header = []) ?public_key
    ?(encode = Fun.id) p claims =
  let public_key = Option.value ~default:(ml_dsa_public_key p) public_key in
  let header =
    (("alg", `String p.name) :: header)
    @ Option.fold ~none:[] ~some:(fun kid -> [ ("kid", `String kid) ]) kid
  in
  let part json = Oauth_mock_server.b64url (Yojson.Safe.to_string json) in
  let message = part (`Assoc header) ^ "." ^ part claims in
  let signature =
    encode (fake_signature ~size:p.signature_size ~public_key ~message)
  in
  message ^ "." ^ Oauth_mock_server.b64url signature

let verify_ml_dsa ?(policy = ml_dsa_policy) external_verifiers jwks tok =
  Jwk_verify.verify_id_token ~jwks ~expected_issuer:"https://idp.camavel.test"
    ~expected_audience:"client-abc" ~expected_nonce:"nonce-xyz" ~now_s ~policy
    ~external_verifiers tok

let test_external_verifier_names () =
  let make alg =
    match
      Jwk_verify.External_verifier.make ~alg
        ~verify:(fun ~public_key:_ ~signature:_ ~message:_ -> true)
    with
    | Ok _ -> "ok"
    | Error `Reserved_algorithm -> "reserved"
    | Error `Unsupported_algorithm -> "unsupported"
  in
  List.iter
    (fun (expected, names) ->
      List.iter
        (fun name -> Alcotest.(check string) name expected (make name))
        names)
    [
      ("ok", [ "ML-DSA-44"; "ML-DSA-65"; "ML-DSA-87" ]);
      ( "reserved",
        [
          "none";
          "HS256";
          "HS384";
          "HS512";
          "RS256";
          "PS256";
          "ES256";
          "ES384";
          "EdDSA";
          "Ed25519";
        ] );
      ( "unsupported",
        [
          "";
          "None";
          "RS384";
          "ES512";
          "Ed448";
          "ml-dsa-44";
          "ML-DSA-44 ";
          "ML-DSA-45";
          "ML_DSA_44";
          "HashML-DSA-44";
          "ML-DSA-44-ES256";
          "SLH-DSA-SHA2-128s";
        ] );
    ]

(* The expected bytes come from the RFC and not from the code under test. *)
let test_ml_dsa_published_examples () =
  let open Yojson.Safe.Util in
  let examples =
    Yojson.Safe.from_file "ml_dsa_rfc9964.json" |> member "examples" |> to_list
  in
  Alcotest.(check int) "examples" 3 (List.length examples);
  List.iter2
    (fun p example ->
      let hex name = hex_decode (example |> member name |> to_string) in
      let jwk = example |> member "jwk" in
      Alcotest.(check string) "alg" p.name (jwk |> member "alg" |> to_string);
      let key =
        match parse_keys [ jwk ] with
        | [ key ] -> key
        | _ -> Alcotest.fail (p.name ^ ": the published key is not accepted")
      in
      let jws = example |> member "jws" |> to_string in
      let dot = String.rindex jws '.' in
      let signing_input = String.sub jws 0 dot in
      let signature =
        String.sub jws (dot + 1) (String.length jws - dot - 1)
        |> Base64.decode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
      in
      let public_key =
        jwk |> member "pub" |> to_string
        |> Base64.decode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
      in
      List.iter
        (fun answer ->
          let calls = ref [] in
          let verifier =
            external_verifier p.name (fun ~public_key ~signature ~message ->
                calls := (public_key, signature, message) :: !calls;
                answer)
          in
          Alcotest.(check bool)
            (p.name ^ ": the verifier decides")
            answer
            (Jwk_verify.For_tests.verify_signature
               ~external_verifiers:[ verifier ] ~alg:p.alg ~signing_input
               ~signature key);
          Alcotest.(check (list (triple string string string)))
            (p.name ^ ": the bytes of the RFC")
            [ (public_key, hex "raw_signature", hex "raw_to_be_signed") ]
            !calls)
        [ true; false ])
    every_ml_dsa examples

let test_ml_dsa_needs_policy_and_verifier () =
  let kb = Oauth_mock_server.generate_keys () in
  let built_in_keys = Oauth_mock_server.jwks_of_bundle kb in
  List.iter
    (fun p ->
      let forbidden = Error (Jwk_verify.Forbidden_algorithm p.name) in
      let calls, verifier = recording_verifier p in
      let jwks = parse_keys (akp_jwk p :: built_in_keys) in
      let tok = ml_dsa_token p standard_claims in
      let none_called label =
        Alcotest.(check int) (p.name ^ ": " ^ label) 0 (List.length !calls)
      in
      Alcotest.(check bool)
        (p.name ^ " is not in the default")
        false
        Jwk_verify.Policy.(allows default p.alg);
      let others =
        List.filter_map
          (fun q -> if q.alg = p.alg then None else Some q.alg)
          every_ml_dsa
      in
      let without_it =
        policy_of ([ Jwk_verify.RS256; PS256; ES256; ES384; EdDSA ] @ others)
      in
      (* The policy comes first: with an empty key set, an accepted algorithm
         would be [Unknown_kid]. *)
      List.iter
        (fun jwks ->
          check_outcome "connected, default policy" forbidden
            (verify_ml_dsa ~policy:Jwk_verify.Policy.default [ verifier ] jwks
               tok);
          check_outcome "connected, every other algorithm" forbidden
            (verify_ml_dsa ~policy:without_it [ verifier ] jwks tok);
          check_outcome "listed, not connected" forbidden
            (verify_ml_dsa [] jwks tok);
          check_outcome "listed, connected for the others" forbidden
            (verify_ml_dsa
               (List.filter_map
                  (fun q ->
                    if q.alg = p.alg then None
                    else Some (snd (recording_verifier q)))
                  every_ml_dsa)
               jwks tok);
          List.iter
            (fun q ->
              if q.alg <> p.alg then
                check_outcome
                  ("listed, connected only for " ^ q.name)
                  forbidden
                  (verify_ml_dsa [ snd (recording_verifier q) ] jwks tok))
            every_ml_dsa;
          check_outcome "two verifiers for one algorithm" forbidden
            (verify_ml_dsa [ verifier; verifier ] jwks tok))
        [ jwks; [] ];
      none_called "the verifier does not run without permission";
      check_outcome "listed and connected, no key"
        (Error (Jwk_verify.Unknown_kid (Some "akp")))
        (verify_ml_dsa [ verifier ] [] tok);
      none_called "the verifier does not run without a key";
      check_accepted
        (p.name ^ " listed and connected")
        (verify_ml_dsa [ verifier ] jwks tok);
      let message = String.sub tok 0 (String.rindex tok '.') in
      let public_key = ml_dsa_public_key p in
      Alcotest.(check (list (triple string string string)))
        (p.name ^ ": arguments")
        [
          ( public_key,
            fake_signature ~size:p.signature_size ~public_key ~message,
            message );
        ]
        !calls;
      (* A verifier that accepts everything still cannot accept another
         algorithm, also with a key that has the same key ID. *)
      let accept_all =
        external_verifier p.name (fun ~public_key:_ ~signature:_ ~message:_ ->
            true)
      in
      let policy = policy_of [ p.alg; RS256; PS256; ES256; ES384; EdDSA ] in
      List.iter
        (fun (_, name, kid, sign) ->
          let good = sign standard_claims in
          let cut = String.rindex good '.' in
          let bad =
            String.sub good 0 cut ^ "."
            ^ Oauth_mock_server.b64url (String.make p.signature_size '\x01')
          in
          let jwks = parse_keys (akp_jwk ~kid p :: built_in_keys) in
          check_accepted
            (name ^ " next to " ^ p.name)
            (verify_ml_dsa ~policy [ accept_all ] jwks good);
          check_outcome
            (name ^ " is not given to the verifier")
            (Error Jwk_verify.Invalid_signature)
            (verify_ml_dsa ~policy [ accept_all ] jwks bad))
        (signers kb);
      List.iter
        (fun alg ->
          check_outcome alg (Error (Jwk_verify.Forbidden_algorithm alg))
            (verify_ml_dsa ~policy [ accept_all ] jwks
               (Oauth_mock_server.sign_unsigned_alg ~alg ~kid:"akp"
                  standard_claims)))
        [ "none"; "HS256"; "HS384"; "HS512"; "ml-dsa-44"; "HashML-DSA-44" ])
    every_ml_dsa

(* A caller can build keys that the parser would skip. They do not use up the
   four attempts for one key ID. *)
let test_limit_ignores_keys_of_wrong_size () =
  let jwk ?alg key = { Jwk_verify.kid = Some "same"; alg; key } in
  let kb = Oauth_mock_server.generate_keys () in
  let short = Mirage_crypto_pk.Rsa.(pub_of_priv (generate ~bits:1024 ())) in
  let four key = List.init 4 (fun _ -> key) in
  let good = jwk (`Rsa (Mirage_crypto_pk.Rsa.pub_of_priv kb.rsa_priv)) in
  let claims = standard_claims in
  List.iter
    (fun (name, policy, tok) ->
      check_accepted
        (name ^ ": short keys first")
        (verify ~policy (four (jwk (`Rsa short)) @ [ good ]) tok))
    [
      ( "RS256",
        policy_of [ Jwk_verify.RS256 ],
        Oauth_mock_server.sign_rs256 ~key:kb.rsa_priv ~kid:"same" claims );
      ( "PS256",
        policy_of [ Jwk_verify.PS256 ],
        Oauth_mock_server.sign_ps256 ~key:kb.rsa_priv ~kid:"same" claims );
    ];
  List.iter
    (fun p ->
      let calls, verifier = recording_verifier p in
      let akp raw = jwk ~alg:p.alg (`Akp raw) in
      let good = akp (ml_dsa_public_key p) in
      let tok = ml_dsa_token ~kid:(Some "same") p claims in
      List.iter
        (fun (label, raw) ->
          calls := [];
          check_accepted
            (p.name ^ ": " ^ label)
            (verify_ml_dsa [ verifier ] (four (akp raw) @ [ good ]) tok);
          Alcotest.(check int)
            (p.name ^ ": " ^ label ^ ", verifier calls")
            1 (List.length !calls))
        [
          ("empty keys first", "");
          ("short keys first", String.make (p.key_size - 1) 'k');
          ("long keys first", String.make (p.key_size + 1) 'k');
        ];
      calls := [];
      check_outcome
        (p.name ^ ": four other keys of the right size first")
        (Error Jwk_verify.Invalid_signature)
        (verify_ml_dsa [ verifier ]
           (four (akp (ml_dsa_public_key ~fill:'k' p)) @ [ good ])
           tok);
      Alcotest.(check int) (p.name ^ ": four calls") 4 (List.length !calls))
    every_ml_dsa

let test_ml_dsa_keys_and_lengths () =
  List.iter
    (fun p ->
      let calls, verifier = recording_verifier p in
      let refused ?(error = Jwk_verify.Invalid_signature) label jwks tok =
        check_outcome
          (p.name ^ ": " ^ label)
          (Error error)
          (verify_ml_dsa [ verifier ] jwks tok);
        Alcotest.(check int)
          (p.name ^ ": " ^ label ^ ", verifier calls")
          0 (List.length !calls)
      in
      let jwk = akp_jwk p in
      let good = ml_dsa_token p standard_claims in
      let other = if p.alg = ML_DSA_44 then ml_dsa_65 else ml_dsa_44 in
      (* Signature lengths *)
      List.iter
        (fun (label, encode) ->
          refused label (parse_keys [ jwk ])
            (ml_dsa_token ~encode p standard_claims))
        [
          ("one byte less", fun s -> String.sub s 0 (String.length s - 1));
          ("one byte more", fun s -> s ^ "\x00");
          ("another algorithm", fun _ -> String.make other.signature_size 'x');
          ("Ed25519 length", fun s -> String.sub s 0 64);
        ];
      (* Keys of the parser *)
      let pub raw = `String (Oauth_mock_server.b64url raw) in
      let raw = ml_dsa_public_key p in
      let ops names = `List (List.map (fun op -> `String op) names) in
      let wrong_length = "AKP key with a wrong length for its alg" in
      let misfit = "key with an alg that does not fit its type or curve" in
      List.iter
        (fun (label, bad, reason) ->
          let set =
            Result.get_ok
              (Jwk_verify.Key_set.of_json (`Assoc [ ("keys", `List [ bad ]) ]))
          in
          Alcotest.(check (list string))
            (p.name ^ ": " ^ label)
            [ reason ]
            (List.map
               (fun (s : Jwk_verify.Key_set.skipped) -> s.reason)
               set.skipped);
          refused label ~error:(Unknown_kid (Some "akp")) set.usable good)
        [
          ("no alg", without_field "alg" jwk, "AKP key without an alg");
          ("no pub", without_field "pub" jwk, "malformed AKP key");
          ( "pub is not base64url",
            with_field "pub" (`String "***") jwk,
            "malformed AKP key" );
          ("pub is a number", with_field "pub" (`Int 1) jwk, "malformed AKP key");
          ("empty pub", with_field "pub" (`String "") jwk, wrong_length);
          ( "one byte less in pub",
            with_field "pub" (pub (String.sub raw 1 (p.key_size - 1))) jwk,
            wrong_length );
          ( "one byte more in pub",
            with_field "pub" (pub (raw ^ "\x00")) jwk,
            wrong_length );
          ( "alg of another size",
            with_field "alg" (`String other.name) jwk,
            wrong_length );
          ("alg ES256", with_field "alg" (`String "ES256") jwk, misfit);
          ( "alg SLH-DSA",
            with_field "alg" (`String "SLH-DSA-SHA2-128s") jwk,
            "key with an unsupported alg" );
          ( "kty of another type",
            with_field "kty" (`String "OKP") jwk,
            "key with an unsupported type or curve" );
          ( "private key",
            with_field "priv" (pub (String.make 32 '\x00')) jwk,
            "AKP key that contains a private key" );
          ( "use enc",
            with_field "use" (`String "enc") jwk,
            "key with a use other than sig" );
          ( "key_ops sign",
            with_field "key_ops" (ops [ "sign" ]) jwk,
            "key with unsuitable key_ops" );
          ( "repeated pub",
            (match jwk with
            | `Assoc fields -> `Assoc (("pub", pub raw) :: fields)),
            "key that repeats a JSON member" );
        ];
      let rsa =
        Oauth_mock_server.rsa_jwk ~alg:p.name ~kid:"akp"
          (Mirage_crypto_pk.Rsa.pub_of_priv
             (Oauth_mock_server.generate_keys ()).rsa_priv)
      in
      refused "RSA key that names ML-DSA" ~error:(Unknown_kid (Some "akp"))
        (parse_keys [ rsa ]) good;
      (* [jwk] is a public type, so the parser may not have checked a key. *)
      let record alg key = [ { Jwk_verify.kid = Some "akp"; alg; key } ] in
      refused "record without an alg" (record None (`Akp raw)) good;
      Alcotest.(check bool)
        (p.name ^ ": the signature check alone also needs an alg")
        false
        (Jwk_verify.For_tests.verify_signature ~external_verifiers:[ verifier ]
           ~alg:p.alg ~signing_input:"message"
           ~signature:
             (fake_signature ~size:p.signature_size ~public_key:raw
                ~message:"message")
           (List.hd (record None (`Akp raw))));
      refused "record with another alg"
        (record (Some other.alg) (`Akp raw))
        good;
      refused "record with a short key"
        (record (Some p.alg) (`Akp (String.sub raw 1 (p.key_size - 1))))
        good;
      refused "record with a long key"
        (record (Some p.alg) (`Akp (raw ^ "\x00")))
        good;
      (* Header and claim rules *)
      List.iter
        (fun (label, header, error) ->
          refused label ~error:(Jwk_verify.Malformed_jwt error)
            (parse_keys [ jwk ])
            (ml_dsa_token ~header p standard_claims))
        [
          ( "crit",
            [ ("crit", `List [ `String "b64" ]) ],
            "Unsupported critical header (\"crit\")" );
          ( "repeated alg",
            [ ("alg", `String p.name) ],
            "The header repeats a JSON member" );
        ];
      check_accepted
        (p.name ^ ": record with everything correct")
        (verify_ml_dsa [ verifier ] (record (Some p.alg) (`Akp raw)) good);
      check_accepted
        (p.name ^ ": key_ops, use, and no kid in the token")
        (verify_ml_dsa [ verifier ]
           (parse_keys
              [
                akp_jwk ~kid:"other"
                  ~public_key:(ml_dsa_public_key ~fill:'o' p)
                  p;
                with_field "use" (`String "sig")
                  (with_field "key_ops" (ops [ "verify" ]) jwk);
              ])
           (ml_dsa_token ~kid:None p standard_claims));
      (* A valid signature does not replace the claim checks. *)
      check_outcome (p.name ^ ": nonce") (Error Jwk_verify.Nonce_mismatch)
        (verify_ml_dsa [ verifier ] (parse_keys [ jwk ])
           (ml_dsa_token p
              (with_field "nonce" (`String "other") standard_claims))))
    every_ml_dsa

let test_external_verifier_exceptions () =
  let p = ml_dsa_65 in
  let jwks = parse_keys [ akp_jwk p ] in
  let tok = ml_dsa_token p standard_claims in
  let raising exn =
    external_verifier p.name (fun ~public_key:_ ~signature:_ ~message:_ ->
        raise exn)
  in
  List.iter
    (fun exn ->
      check_outcome (Printexc.to_string exn)
        (Error Jwk_verify.Invalid_signature)
        (verify_ml_dsa [ raising exn ] jwks tok))
    [ Failure "broken"; Invalid_argument "length"; Not_found; Eio.Time.Timeout ];
  (* One key that the implementation cannot read does not hide the next one. *)
  let bad = ml_dsa_public_key ~fill:'b' p in
  let picky =
    external_verifier p.name (fun ~public_key ~signature ~message ->
        if String.equal public_key bad then failwith "cannot decode the key"
        else
          String.equal signature
            (fake_signature ~size:p.signature_size ~public_key ~message))
  in
  check_accepted "the next key is tried"
    (verify_ml_dsa [ picky ]
       (parse_keys [ akp_jwk ~public_key:bad p; akp_jwk p ])
       tok);
  (* These are not results of the verification. The next key is not tried, and
     the backtrace still starts in the verifier. *)
  let record = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  Fun.protect
    ~finally:(fun () -> Printexc.record_backtrace record)
    (fun () ->
      List.iter
        (fun exn ->
          let label = Printexc.to_string exn in
          let calls = ref 0 in
          let failing =
            external_verifier p.name (fun ~public_key ~signature:_ ~message:_ ->
                incr calls;
                if String.equal public_key bad then raise exn else true)
          in
          let two_keys = parse_keys [ akp_jwk ~public_key:bad p; akp_jwk p ] in
          match verify_ml_dsa [ failing ] two_keys tok with
          | Ok _ | Error _ -> Alcotest.fail (label ^ " is not raised again")
          | exception raised ->
              let backtrace = Printexc.get_raw_backtrace () in
              Alcotest.(check bool) label true (raised == exn);
              Alcotest.(check int) (label ^ ": one call") 1 !calls;
              let origin =
                Option.bind (Printexc.backtrace_slots backtrace) (fun slots ->
                    Option.map
                      (fun (l : Printexc.location) ->
                        Filename.basename l.filename)
                      (Printexc.Slot.location slots.(0)))
              in
              Alcotest.(check (option string))
                (label ^ ": backtrace") (Some "oauth_driver_test.ml") origin)
        [ Eio.Cancel.Cancelled Exit; Out_of_memory; Stack_overflow; Sys.Break ]);
  Eio_main.run @@ fun _ ->
  let started, start = Eio.Promise.create () in
  let continued = ref false in
  let waiting =
    external_verifier p.name (fun ~public_key:_ ~signature:_ ~message:_ ->
        Eio.Promise.resolve start ();
        Eio.Fiber.await_cancel ())
  in
  Eio.Fiber.first
    (fun () ->
      ignore (verify_ml_dsa [ waiting ] jwks tok);
      continued := true)
    (fun () -> Eio.Promise.await started);
  Alcotest.(check bool) "a cancelled fiber does not continue" false !continued

let test_ml_dsa_key_set_for_policy () =
  let kb = Oauth_mock_server.generate_keys () in
  let set =
    Result.get_ok
      (Jwk_verify.Key_set.of_json
         (`Assoc
            [
              ( "keys",
                `List
                  (akp_jwk ml_dsa_65
                  :: akp_jwk ~kid:"small" ml_dsa_44
                  :: Oauth_mock_server.jwks_of_bundle kb) );
            ]))
  in
  Alcotest.(check int) "all keys are readable" 7 (List.length set.usable);
  let check label policy expected =
    let kept = Jwk_verify.Key_set.for_policy policy set in
    Alcotest.(check (list (pair (option string) string)))
      label
      (List.map
         (fun kid ->
           (Some kid, "AKP key with an alg that the policy does not allow"))
         expected)
      (List.map
         (fun (s : Jwk_verify.Key_set.skipped) -> (s.kid, s.reason))
         kept.skipped);
    Alcotest.(check int)
      (label ^ ": the others stay")
      (7 - List.length expected)
      (List.length kept.usable)
  in
  check "default" Jwk_verify.Policy.default [ "akp"; "small" ];
  check "ML-DSA-65" (policy_of [ ML_DSA_65; RS256 ]) [ "small" ];
  check "both" (policy_of [ ML_DSA_65; ML_DSA_44 ]) []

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

let test_policy_in_sign_in () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let client_id = "policy-client" and raw_secret = "policy-client-secret" in
  let client_secret =
    Result.get_ok (Camavel.Secret.of_nonempty_token raw_secret)
  in
  let mock =
    Oauth_mock_server.start ~sw ~net ~clock ~client_id ~client_secret:raw_secret
      ()
  in
  let base = Oauth_mock_server.base_url mock in
  let redirect_uri = Uri.of_string "http://127.0.0.1/auth/callback" in
  let discovered ?id_token_policy () =
    Result.get_ok
      (Provider.oidc_discover ~net ~clock ~name:"idp" ~issuer:base ~client_id
         ~client_secret ~redirect_uri ?id_token_policy
         ~allow_insecure_http_for_tests:true ())
  in
  let google ?id_token_policy () =
    Result.get_ok
      (Provider.google ~client_id ~client_secret ~redirect_uri
         ~endpoints:(discovered ()).endpoints ?id_token_policy
         ~allow_insecure_http_for_tests:true ())
  in
  let codes = ref 0 in
  let sign_in config alg =
    let client = Oauth_client.create ~net ~clock config in
    let session =
      Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
    in
    let location =
      Oauth_client.begin_authorization client ~session () |> fun response ->
      Uri.of_string
        (Option.get (Camavel_http.Response.header response "Location"))
    in
    incr codes;
    let code = Printf.sprintf "policy_code_%d" !codes in
    Oauth_mock_server.register_auth_code mock ~code
      ~code_challenge:(extract_query_param location "code_challenge")
      ~nonce:(extract_query_param location "nonce")
      ~sub:"policy-user" ~email:"policy@camavel.test" ~email_verified:true ~alg
      ();
    Oauth_client.complete_callback client ~session
      (Camavel_http.Request.make ~meth:GET
         ~target:
           (Printf.sprintf "/auth/callback?code=%s&state=%s" code
              (Uri.pct_encode (extract_query_param location "state")))
         ())
  in
  let algs =
    [
      (`RS256, Jwk_verify.RS256, "RS256");
      (`ES256, ES256, "ES256");
      (`ES384, ES384, "ES384");
      (`EdDSA, EdDSA, "EdDSA");
      (`Ed25519, EdDSA, "Ed25519");
      (`PS256, PS256, "PS256");
    ]
  in
  let check_signed_in label = function
    | Ok ((profile : Oauth_client.profile), _, _) ->
        Alcotest.(check string) label "policy-user" profile.provider_user_id
    | Error err ->
        Alcotest.fail (Format.asprintf "%s: %a" label Oauth_client.pp_error err)
  in
  List.iter
    (fun (preset, default, limited) ->
      List.iter
        (fun (signed, alg, name) ->
          let label = preset ^ " " ^ name in
          let check_forbidden label = function
            | Error
                (Oauth_client.Id_token_verification_failed
                   (Jwk_verify.Forbidden_algorithm refused)) ->
                Alcotest.(check string) label name refused
            | _ -> Alcotest.fail (label ^ ": expected Forbidden_algorithm")
          in
          (if alg = Jwk_verify.PS256 then check_forbidden else check_signed_in)
            (label ^ " without configuration")
            (sign_in default signed);
          check_signed_in (label ^ " when allowed")
            (sign_in (limited (policy_of [ alg ])) signed);
          (* Discovery advertises all of them, which must not widen the policy. *)
          let others =
            List.filter_map
              (fun (_, a, _) -> if a = alg then None else Some a)
              algs
          in
          check_forbidden
            (label ^ " when not allowed")
            (sign_in (limited (policy_of others)) signed))
        algs)
    [
      ("discovery", discovered (), fun p -> discovered ~id_token_policy:p ());
      ("google", google (), fun p -> google ~id_token_policy:p ());
    ]

(* ------------------------------------------------------------------ *)
(* Suite: Key requests                                                 *)
(* ------------------------------------------------------------------ *)

(* The real clock moved by [offset] seconds, with sleeps of at most
   [longest_sleep] seconds. *)
let shifted_clock ~offset ?(longest_sleep = ref infinity)
    (clock : float Eio.Time.clock_ty Eio.Resource.t) =
  let module Shifted = struct
    type t = unit
    type time = float

    let now () = Eio.Time.now clock +. !offset

    let sleep_until () time =
      Eio.Time.sleep clock (Float.min !longest_sleep (time -. now ()))
  end in
  let handler = Eio.Time.Pi.clock (module Shifted) in
  (Eio.Resource.T ((), handler) : float Eio.Time.clock_ty Eio.Resource.t)

type key_request_test = {
  mock : Oauth_mock_server.t;
  client :
    ?id_token_policy:Jwk_verify.Policy.t ->
    ?external_verifiers:Jwk_verify.External_verifier.t list ->
    ?trusted_audiences:string list ->
    unit ->
    Oauth_client.t;
  sign_in :
    ?alg:Oauth_mock_server.token_alg ->
    ?extra_audience:string ->
    Oauth_client.t ->
    string;
      (** ["signed in"] or the error text. *)
  profile :
    sub:string -> Oauth_client.t -> (Oauth_client.profile, string) result;
  userinfo_client : unit -> Oauth_client.t;
      (** Reads the user from [/user] and does not use ID tokens. *)
  advance : float -> unit;  (** Lets time pass on both clocks. *)
  move_wall_clock : float -> unit;
      (** Moves only the wall clock, for the client and the provider. *)
  limit_sleep : float -> unit;
      (** Makes the client's timeouts at most this long. *)
  requests : string -> int -> unit;
      (** Checks how many JWKS requests were made since the last check. *)
}

let with_key_requests f () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let real_clock =
    (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)
  in
  let wall = ref 0.0 and elapsed = ref 0.0 and longest_sleep = ref infinity in
  let clock = shifted_clock ~offset:wall ~longest_sleep real_clock in
  let provider_clock = shifted_clock ~offset:wall real_clock in
  let monotonic_now () =
    Mtime.Span.of_float_ns (!elapsed *. 1e9)
    |> Option.get
    |> Mtime.add_span (Mtime_clock.now ())
    |> Option.get
  in
  let move by seconds = by := !by +. seconds in
  let client_id = "keys-client" and raw_secret = "keys-client-secret" in
  let mock =
    Oauth_mock_server.start ~sw ~net ~clock:provider_clock ~client_id
      ~client_secret:raw_secret ()
  in
  let config ?id_token_policy ?trusted_audiences () =
    Provider.oidc_discover ~net ~clock ~name:"idp"
      ~issuer:(Oauth_mock_server.issuer mock)
      ~client_id
      ~client_secret:
        (Result.get_ok (Camavel.Secret.of_nonempty_token raw_secret))
      ~redirect_uri:(Uri.of_string "http://127.0.0.1/auth/callback")
      ?id_token_policy ?trusted_audiences ~allow_insecure_http_for_tests:true ()
    |> Result.get_ok
  in
  let userinfo_client () =
    let config = config () in
    let endpoint path =
      Some (Uri.of_string (Oauth_mock_server.base_url mock ^ path))
    in
    Oauth_client.create ~net ~clock
      {
        config with
        require_oidc_id_token = false;
        endpoints =
          {
            config.endpoints with
            userinfo_endpoint = endpoint "/user";
            emails_endpoint = endpoint "/user/emails";
          };
      }
  in
  let client ?id_token_policy ?external_verifiers ?trusted_audiences () =
    config ?id_token_policy ?trusted_audiences ()
    |> Oauth_client.create ~net ~clock ?external_verifiers
    |> Oauth_client.For_tests.with_monotonic_clock monotonic_now
  in
  let codes = ref 0 in
  let complete ?(alg = `RS256) ?extra_audience ?(sub = "keys-user") client =
    let session =
      Camavel_http.Session_store.Driver.fresh_at ~now_s:(Eio.Time.now clock)
    in
    let response = Oauth_client.begin_authorization client ~session () in
    let location =
      Uri.of_string
        (Option.get (Camavel_http.Response.header response "Location"))
    in
    incr codes;
    let code = Printf.sprintf "keys_code_%d" !codes in
    Oauth_mock_server.register_auth_code mock ~code
      ~code_challenge:(extract_query_param location "code_challenge")
      ~nonce:(Option.value ~default:"" (Uri.get_query_param location "nonce"))
      ~sub ~email:"keys@camavel.test" ~email_verified:true ~alg ?extra_audience
      ();
    match
      Oauth_client.complete_callback client ~session
        (Camavel_http.Request.make ~meth:GET
           ~target:
             (Printf.sprintf "/auth/callback?code=%s&state=%s" code
                (Uri.pct_encode (extract_query_param location "state")))
           ())
    with
    | Ok (profile, _, _) -> Ok profile
    | Error err -> Error (Format.asprintf "%a" Oauth_client.pp_error err)
  in
  let sign_in ?alg ?extra_audience client =
    match complete ?alg ?extra_audience client with
    | Ok _ -> "signed in"
    | Error message -> message
  in
  let seen = ref 0 in
  let requests label expected =
    let total = Oauth_mock_server.jwks_requests mock in
    Alcotest.(check int) (label ^ ": JWKS requests") expected (total - !seen);
    seen := total
  in
  f
    {
      mock;
      client;
      sign_in;
      profile = (fun ~sub client -> complete ~sub client);
      userinfo_client;
      advance =
        (fun seconds ->
          move elapsed seconds;
          move wall seconds);
      move_wall_clock = move wall;
      limit_sleep = (fun seconds -> longest_sleep := seconds);
      requests;
    }

let check_text = Alcotest.(check string)
let signed_in = "signed in"

let rsa_jwk_of mock =
  List.hd
    (Oauth_mock_server.jwks_of_bundle (Oauth_mock_server.signing_keys mock))

let publish mock keys =
  Oauth_mock_server.set_jwks mock (Some (`Assoc [ ("keys", `List keys) ]))

let unknown_kid kid =
  Printf.sprintf "OIDC ID-token verification failed: Unknown JWK kid %S" kid

let test_audiences_in_sign_in t =
  let default = t.client () in
  let trusting = t.client ~trusted_audiences:[ "reports-api" ] () in
  List.iter
    (fun (label, client) ->
      check_text (label ^ ", one audience") signed_in (t.sign_in client);
      check_text
        (label ^ ", unknown audience")
        ("OIDC ID-token verification failed: "
        ^ outcome (Error Jwk_verify.Untrusted_audience))
        (t.sign_in ~extra_audience:"unknown" client))
    [ ("default", default); ("trusting", trusting) ];
  check_text "default, second audience"
    ("OIDC ID-token verification failed: "
    ^ outcome (Error Jwk_verify.Untrusted_audience))
    (t.sign_in ~extra_audience:"reports-api" default);
  check_text "trusting, second audience" signed_in
    (t.sign_in ~extra_audience:"reports-api" trusting)

let test_exact_subjects t =
  let lines = ref [] in
  let previous = Logs.reporter () in
  Logs.set_reporter
    {
      report =
        (fun _ level ~over k message ->
          message @@ fun ?header:_ ?tags fmt ->
          Format.kasprintf
            (fun text ->
              let tag def = Option.bind tags (Logs.Tag.find def) in
              let module Log = Camavel.Telemetry.Log in
              if level = Logs.Warning then
                lines :=
                  ( tag Log.event_tag,
                    text
                    ^ Option.fold ~none:""
                        ~some:(fun f -> Yojson.Safe.to_string (`Assoc f))
                        (tag Log.fields_tag) )
                  :: !lines;
              over ();
              k ())
            fmt);
    };
  Fun.protect ~finally:(fun () -> Logs.set_reporter previous) @@ fun () ->
  let check label ~warnings expected actual =
    Alcotest.(check (result string string))
      label expected
      (Result.map (fun (p : Oauth_client.profile) -> p.provider_user_id) actual);
    Alcotest.(check int) (label ^ ": warnings") warnings (List.length !lines);
    List.iter
      (fun (event, text) ->
        Alcotest.(check (option string))
          (label ^ ": event") (Some "oauth.subject_outer_whitespace") event;
        List.iter
          (fun (part, expected) ->
            Alcotest.(check bool)
              (label ^ ": the warning contains " ^ part)
              expected
              (contains_sub ~haystack:text ~needle:part))
          [
            ({|"provider":"idp"|}, true);
            ("Subject identifiers", true);
            ("uid-7", false);
          ])
      !lines;
    lines := []
  in
  let id_token = t.client () and userinfo = t.userinfo_client () in
  let from_userinfo id =
    Oauth_mock_server.set_github_id t.mock id;
    t.profile ~sub:"unused" userinfo
  in
  check "ID token" ~warnings:0 (Ok "uid-7") (t.profile ~sub:"uid-7" id_token);
  check "UserInfo" ~warnings:0 (Ok "uid-7") (from_userinfo (`String "uid-7"));
  check "UserInfo number" ~warnings:0 (Ok "7") (from_userinfo (`Int 7));
  List.iter
    (fun id ->
      check
        (Printf.sprintf "ID token %S" id)
        ~warnings:1 (Ok id)
        (t.profile ~sub:id id_token);
      check
        (Printf.sprintf "UserInfo %S" id)
        ~warnings:1 (Ok id)
        (from_userinfo (`String id)))
    [ " uid-7"; "uid-7 "; "\tuid-7\n" ];
  List.iter
    (fun id ->
      check
        (Printf.sprintf "ID token %S" id)
        ~warnings:0
        (Error
           {|OIDC ID-token verification failed: JWT missing required claim "sub"|})
        (t.profile ~sub:id id_token);
      check
        (Printf.sprintf "UserInfo %S" id)
        ~warnings:0
        (Error
           "OAuth userinfo fetch failed: GitHub /user response has a missing, \
            empty, or blank id")
        (from_userinfo (`String id)))
    [ ""; " "; "\t\n" ]

(* The size of the response is the only limit for the keys that one token can
   make the client try. *)
let test_key_set_size t =
  let client = t.client () in
  let keys = Oauth_mock_server.(jwks_of_bundle (signing_keys t.mock)) in
  let filler size =
    `Assoc [ ("kty", `String "unused"); ("x", `String (String.make size 'x')) ]
  in
  let size jwks =
    String.length (Yojson.Safe.to_string (`Assoc [ ("keys", `List jwks) ]))
  in
  let limit = 131_072 in
  let room = limit - size (filler 0 :: keys) in
  publish t.mock (filler (room + 1) :: keys);
  check_text "one byte too large"
    "OAuth token exchange failed: HTTP response exceeded 131072 byte limit"
    (t.sign_in client);
  publish t.mock (filler room :: keys);
  check_text "the largest key set" signed_in (t.sign_in client)

let test_rsa_keys_for_both_algorithms t =
  let client =
    t.client ~id_token_policy:(policy_of [ Jwk_verify.RS256; PS256 ]) ()
  in
  let keys = Oauth_mock_server.signing_keys t.mock in
  let jwk ?alg kid key =
    Oauth_mock_server.rsa_jwk ?alg ~kid (Mirage_crypto_pk.Rsa.pub_of_priv key)
  in
  let refused kid reason =
    Printf.sprintf
      "OAuth token exchange failed: The provider publishes signing key %S, but \
       Camavel cannot use it (%s)"
      kid reason
  in
  check_text "RS256 with separate keys" signed_in (t.sign_in client);
  check_text "PS256 with separate keys" signed_in (t.sign_in ~alg:`PS256 client);
  t.requests "separate keys" 1;
  let good = List.nth (Oauth_mock_server.jwks_of_bundle keys) 1 in
  List.iter
    (fun (label, jwks, reason) ->
      publish t.mock (good :: jwks);
      t.advance 301.0;
      check_text label (refused keys.rsa_kid reason) (t.sign_in client);
      t.requests label 1;
      (* The key is published, so another request would not help. *)
      check_text label (refused keys.rsa_kid reason) (t.sign_in client);
      t.requests (label ^ " again") 0)
    [
      ("no alg", [ jwk keys.rsa_kid keys.rsa_priv ], no_alg_reason);
      ( "one key under two IDs",
        [
          jwk ~alg:"RS256" keys.rsa_kid keys.rsa_priv;
          jwk ~alg:"PS256" "other" keys.rsa_priv;
        ],
        two_algs_reason );
    ]

let test_forbidden_token_needs_no_keys t =
  let client = t.client ~id_token_policy:(policy_of [ Jwk_verify.ES384 ]) () in
  let refused =
    "OIDC ID-token verification failed: Forbidden JWT algorithm \"RS256\""
  in
  check_text "refused" refused (t.sign_in client);
  t.requests "forbidden token" 0;
  (* The reason must not depend on what the provider publishes. *)
  Oauth_mock_server.set_jwks t.mock (Some `Null);
  check_text "refused with a broken key set" refused (t.sign_in client);
  t.requests "forbidden token with a broken key set" 0;
  Oauth_mock_server.set_jwks t.mock None;
  check_text "allowed token" signed_in (t.sign_in ~alg:`ES384 client);
  t.requests "allowed token" 1;
  check_text "cached" signed_in (t.sign_in ~alg:`ES384 client);
  t.requests "cached" 0

let test_no_usable_keys t =
  let client = t.client () in
  let rsa = rsa_jwk_of t.mock in
  let error reasons =
    "OAuth token exchange failed: The provider does not publish a usable \
     signing key" ^ reasons
  in
  publish t.mock [ without_field "n" rsa ];
  let malformed = error " (skipped: malformed RSA key)" in
  check_text "first callback" malformed (t.sign_in client);
  t.requests "first callback" 1;
  check_text "second callback" malformed (t.sign_in client);
  t.requests "second callback" 0;
  (* The corrected set is used when the cached one expires. *)
  Oauth_mock_server.set_jwks t.mock None;
  t.advance 301.0;
  check_text "after the cache expires" signed_in (t.sign_in client);
  t.requests "after the cache expires" 1;
  (* Every kind of skip is counted, and no key content is shown. *)
  let client = t.client () in
  publish t.mock
    [
      with_field "use" (`String "enc") (with_field "kid" (`String "a") rsa);
      with_field "use" (`String "enc") (with_field "kid" (`String "b") rsa);
      with_field "key_ops" (`String "verify") rsa;
      `String "secret-looking-entry";
    ];
  let text = t.sign_in client in
  check_text "mixed reasons"
    (error
       " (skipped: entry that is not an object, key with a use other than sig \
        (2 times), key with unsuitable key_ops)")
    text;
  (* An empty set can be a rotation in progress, so it is requested again. *)
  let client = t.client () in
  publish t.mock [];
  t.requests "mixed reasons" 1;
  check_text "empty set" (error "") (t.sign_in client);
  t.requests "empty set" 1;
  Oauth_mock_server.set_jwks t.mock None;
  check_text "keys published again" signed_in (t.sign_in client);
  t.requests "keys published again" 1

let test_published_but_unusable_kid t =
  let client = t.client () in
  let keys = Oauth_mock_server.signing_keys t.mock in
  let all = Oauth_mock_server.jwks_of_bundle keys in
  let weak =
    let key = Mirage_crypto_pk.Rsa.generate ~bits:1024 () in
    List.hd (Oauth_mock_server.jwks_of_bundle { keys with rsa_priv = key })
  in
  publish t.mock (weak :: List.tl all);
  let refused =
    Printf.sprintf
      "OAuth token exchange failed: The provider publishes signing key %S, but \
       Camavel cannot use it (RSA key shorter than 2048 bits)"
      keys.rsa_kid
  in
  check_text "first callback" refused (t.sign_in client);
  t.requests "first callback" 1;
  check_text "second callback" refused (t.sign_in client);
  check_text "third callback" refused (t.sign_in client);
  t.requests "later callbacks" 0;
  check_text "the other keys stay available" signed_in
    (t.sign_in ~alg:`ES256 client);
  t.requests "the other keys" 0;
  (* Another entry with the same kid that is usable wins. *)
  let client = t.client () in
  publish t.mock (weak :: all);
  check_text "same kid, one usable" signed_in (t.sign_in client)

let test_forced_refresh_limit t =
  let client = t.client () in
  let old_keys =
    Oauth_mock_server.jwks_of_bundle (Oauth_mock_server.signing_keys t.mock)
  in
  check_text "warm the cache" signed_in (t.sign_in client);
  t.requests "warm the cache" 1;
  (* A rotation right after a request is found at once. *)
  Oauth_mock_server.rotate_keys t.mock;
  check_text "first rotation" signed_in (t.sign_in client);
  t.requests "first rotation" 1;
  check_text "after the rotation" signed_in (t.sign_in client);
  t.requests "after the rotation" 0;
  (* The provider signs with a key that it does not publish. *)
  Oauth_mock_server.rotate_keys ~suffix:"v3" t.mock;
  publish t.mock old_keys;
  List.iter
    (fun n ->
      check_text
        (Printf.sprintf "unpublished key %d" n)
        (unknown_kid "rsa-v3") (t.sign_in client))
    [ 1; 2; 3 ];
  t.requests "within 30 seconds of the last forced request" 0;
  t.advance 31.0;
  List.iter
    (fun _ -> check_text "again" (unknown_kid "rsa-v3") (t.sign_in client))
    [ 1; 2; 3 ];
  t.requests "one more after 30 seconds" 1;
  Oauth_mock_server.set_jwks t.mock None;
  t.advance 31.0;
  check_text "published at last" signed_in (t.sign_in client);
  t.requests "published at last" 1;
  (* A client that has just requested the keys does not request them twice. *)
  let fresh = t.client () in
  publish t.mock old_keys;
  check_text "cold cache" (unknown_kid "rsa-v3") (t.sign_in fresh);
  t.requests "cold cache" 1;
  Oauth_mock_server.set_jwks t.mock None;
  check_text "next callback" signed_in (t.sign_in fresh);
  t.requests "next callback" 1

let test_concurrent_requests t =
  let client = t.client () in
  let everyone label =
    Eio.Fiber.List.iter
      (fun _ -> check_text label signed_in (t.sign_in client))
      [ 1; 2; 3; 4; 5 ];
    t.requests label 1
  in
  everyone "cold cache";
  Oauth_mock_server.rotate_keys t.mock;
  everyone "rotation";
  t.advance 301.0;
  everyone "expired cache";
  (* A failed request is shared as well, and is not remembered. *)
  Oauth_mock_server.set_jwks t.mock (Some `Null);
  t.advance 301.0;
  Eio.Fiber.List.iter
    (fun _ ->
      check_text "broken"
        "OAuth token exchange failed: Expected JSON object for JWKS"
        (t.sign_in client))
    [ 1; 2; 3 ];
  t.requests "broken" 1;
  Oauth_mock_server.set_jwks t.mock None;
  check_text "repaired" signed_in (t.sign_in client);
  t.requests "repaired" 1

(* Starts a sign-in and cancels it when the provider has received its JWKS
   request, as when the browser goes away. [meanwhile] runs next to it. *)
let cancelled_sign_in ?(meanwhile = ignore) t client =
  let before = Oauth_mock_server.jwks_requests t.mock in
  let wait_for_request () =
    while Oauth_mock_server.jwks_requests t.mock = before do
      Eio.Fiber.yield ()
    done
  in
  let completed = ref false in
  Eio.Fiber.both
    (fun () ->
      Eio.Fiber.first
        (fun () ->
          ignore (t.sign_in client);
          completed := true)
        wait_for_request)
    (fun () ->
      wait_for_request ();
      meanwhile ());
  Alcotest.(check bool) "the first sign-in was cancelled" false !completed

let test_cancelled_request t =
  (* Cold cache: the result is kept although nobody waited for it. *)
  let client = t.client () in
  cancelled_sign_in t client;
  check_text "after a cold request" signed_in (t.sign_in client);
  t.requests "cold cache" 1;
  (* Forced requests count towards the limit when they start. *)
  Oauth_mock_server.rotate_keys t.mock;
  let old_keys =
    Oauth_mock_server.jwks_of_bundle (Oauth_mock_server.generate_keys ())
  in
  publish t.mock old_keys;
  cancelled_sign_in t client;
  t.requests "first forced request" 1;
  List.iter
    (fun _ ->
      check_text "within the limit" (unknown_kid "rsa-v2") (t.sign_in client))
    [ 1; 2 ];
  t.requests "within the limit" 0;
  Oauth_mock_server.set_jwks t.mock None;
  t.advance 31.0;
  (* A waiting callback gets the result of the request that was cancelled. *)
  cancelled_sign_in t client ~meanwhile:(fun () ->
      check_text "waiting" signed_in (t.sign_in client));
  check_text "later" signed_in (t.sign_in client);
  t.requests "shared with a waiting callback" 1

let test_cancelled_request_that_fails t =
  let client = t.client () in
  check_text "warm the cache" signed_in (t.sign_in client);
  t.requests "warm the cache" 1;
  let fails label error =
    t.advance 31.0;
    cancelled_sign_in t client ~meanwhile:(fun () ->
        check_text (label ^ ", waiting")
          ("OAuth token exchange failed: " ^ error)
          (t.sign_in client));
    t.requests label 1;
    check_text (label ^ ", later") (unknown_kid "rsa-v2") (t.sign_in client);
    t.requests (label ^ ", later") 0
  in
  Oauth_mock_server.rotate_keys t.mock;
  Oauth_mock_server.set_jwks t.mock (Some `Null);
  fails "broken key set" "Expected JSON object for JWKS";
  (* The timeout still ends a request whose callback was cancelled. *)
  Oauth_mock_server.set_jwks_delay t.mock 5.0;
  t.limit_sleep 0.3;
  let started = Unix.gettimeofday () in
  fails "no answer" "Provider HTTP request timed out";
  Alcotest.(check bool)
    "the timeout applies" true
    (Unix.gettimeofday () -. started < 3.0);
  t.limit_sleep infinity;
  Oauth_mock_server.set_jwks_delay t.mock 0.0;
  Oauth_mock_server.set_jwks t.mock None;
  t.advance 31.0;
  check_text "recovered" signed_in (t.sign_in client);
  t.requests "recovered" 1

(* A suspended Linux host and a wall clock that is set forward look the same:
   only the wall clock moves. *)
let test_cache_age t =
  let client = t.client () in
  let keys =
    Oauth_mock_server.jwks_of_bundle (Oauth_mock_server.signing_keys t.mock)
  in
  let removed = unknown_kid "rsa-v1" in
  (* Caches the key, removes it at the provider, and lets [before] and [after]
     happen. The key must work until then and not afterwards. *)
  let check label ~before ~after =
    Oauth_mock_server.set_jwks t.mock None;
    t.advance 301.0;
    check_text (label ^ ": cached") signed_in (t.sign_in client);
    t.requests (label ^ ": cached") 1;
    publish t.mock (List.tl keys);
    before ();
    check_text (label ^ ": still fresh") signed_in (t.sign_in client);
    t.requests (label ^ ": still fresh") 0;
    after ();
    check_text (label ^ ": expired") removed (t.sign_in client);
    t.requests (label ^ ": expired") 1
  in
  check "normal time"
    ~before:(fun () -> t.advance 290.0)
    ~after:(fun () -> t.advance 11.0);
  check "suspend"
    ~before:(fun () -> t.move_wall_clock 290.0)
    ~after:(fun () -> t.move_wall_clock 11.0);
  check "wall clock set forward" ~before:ignore ~after:(fun () ->
      t.move_wall_clock 86_400.0);
  check "wall clock set back"
    ~before:(fun () ->
      t.move_wall_clock (-86_400.0);
      t.advance 290.0)
    ~after:(fun () -> t.advance 11.0);
  (* Token times use only the wall clock: a day on the monotonic clock does not
     expire a token that the provider has just issued. *)
  Oauth_mock_server.set_jwks t.mock None;
  t.move_wall_clock (-86_400.0);
  t.advance 86_400.0;
  check_text "token times" signed_in (t.sign_in client)

let test_forced_request_interval t =
  let client = t.client () in
  let keys =
    Oauth_mock_server.jwks_of_bundle (Oauth_mock_server.signing_keys t.mock)
  in
  publish t.mock (List.tl keys);
  let sign_in label expected =
    check_text label (unknown_kid "rsa-v1") (t.sign_in client);
    t.requests label expected
  in
  sign_in "fill the cache" 1;
  sign_in "first forced request" 1;
  let check label ~before ~after =
    before ();
    sign_in (label ^ ": too soon") 0;
    after ();
    sign_in (label ^ ": allowed") 1;
    sign_in (label ^ ": limited again") 0
  in
  check "normal time"
    ~before:(fun () -> t.advance 20.0)
    ~after:(fun () -> t.advance 11.0);
  check "suspend"
    ~before:(fun () -> t.move_wall_clock 20.0)
    ~after:(fun () -> t.move_wall_clock 11.0);
  check "wall clock set forward" ~before:ignore ~after:(fun () ->
      t.move_wall_clock 120.0);
  check "wall clock set back"
    ~before:(fun () ->
      t.move_wall_clock (-86_400.0);
      t.advance 20.0)
    ~after:(fun () -> t.advance 11.0);
  (* A large step also expires the cache, so it allows a normal request and a
     forced one. *)
  t.move_wall_clock 86_400.0;
  sign_in "large step: expired cache" 1;
  sign_in "large step: forced" 1;
  sign_in "large step: limited again" 0

let test_ml_dsa_sign_in t =
  let p = ml_dsa_65 in
  let calls, verifier = recording_verifier p in
  let keys = Oauth_mock_server.signing_keys t.mock in
  let built_in = Oauth_mock_server.jwks_of_bundle keys in
  let alg = `Signed_by (ml_dsa_token p) in
  let policy = policy_of [ Jwk_verify.RS256; ML_DSA_65 ] in
  let client ?(id_token_policy = policy) () =
    t.client ~id_token_policy ~external_verifiers:[ verifier ] ()
  in
  publish t.mock (akp_jwk p :: built_in);
  let connected = client () in
  check_text "ML-DSA" signed_in (t.sign_in ~alg connected);
  Alcotest.(check int) "one verification" 1 (List.length !calls);
  check_text "RS256 with the same client" signed_in (t.sign_in connected);
  check_text "ML-DSA from the cache" signed_in (t.sign_in ~alg connected);
  t.requests "one key set for all" 1;
  Alcotest.(check int) "two verifications" 2 (List.length !calls);
  check_text "a wrong signature"
    "OIDC ID-token verification failed: Invalid JWT signature"
    (t.sign_in
       ~alg:
         (`Signed_by
            (ml_dsa_token ~encode:(fun s -> String.map (fun _ -> 'x') s) p))
       connected);
  t.requests "a wrong signature" 0;
  (* A rotated ML-DSA key is found like any other. *)
  let next = ml_dsa_public_key ~fill:'n' p in
  publish t.mock (akp_jwk ~kid:"next" ~public_key:next p :: built_in);
  check_text "a new key ID" signed_in
    (t.sign_in
       ~alg:(`Signed_by (ml_dsa_token ~kid:(Some "next") ~public_key:next p))
       connected);
  t.requests "a new key ID" 1;
  (* The callback does not turn a resource failure into a sign-in error. *)
  let exhausted =
    t.client ~id_token_policy:policy
      ~external_verifiers:
        [
          external_verifier p.name (fun ~public_key:_ ~signature:_ ~message:_ ->
              raise Out_of_memory);
        ]
      ()
  in
  publish t.mock (akp_jwk p :: built_in);
  Alcotest.check_raises "a resource failure" Out_of_memory (fun () ->
      ignore (t.sign_in ~alg exhausted));
  t.requests "a resource failure" 1;
  let count = List.length !calls in
  (* Connected, but not in the policy: refused without a key request. *)
  let default = client ~id_token_policy:Jwk_verify.Policy.default () in
  check_text "default policy"
    "OIDC ID-token verification failed: Forbidden JWT algorithm \"ML-DSA-65\""
    (t.sign_in ~alg default);
  t.requests "default policy" 0;
  (* The published ML-DSA key does not change sign-in for such a client. *)
  publish t.mock (akp_jwk ~kid:keys.rsa_kid p :: List.tl built_in);
  let unusable =
    Printf.sprintf
      "OAuth token exchange failed: The provider publishes signing key %S, but \
       Camavel cannot use it (AKP key with an alg that the policy does not \
       allow)"
      keys.rsa_kid
  in
  check_text "an ML-DSA key with the ID of the token" unusable
    (t.sign_in default);
  t.requests "first request" 1;
  check_text "again" unusable (t.sign_in default);
  t.requests "the key is published" 0;
  publish t.mock [ akp_jwk p ];
  t.advance 301.0;
  check_text "only ML-DSA keys"
    "OAuth token exchange failed: The provider does not publish a usable \
     signing key (skipped: AKP key with an alg that the policy does not allow)"
    (t.sign_in default);
  t.requests "only ML-DSA keys" 1;
  Alcotest.(check int) "the verifier did not run" count (List.length !calls)

let test_missing_external_verifier () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let google id_token_policy =
    Result.get_ok
      (Provider.google ~client_id:"id"
         ~client_secret:(Result.get_ok (Camavel.Secret.of_nonempty_token "s3"))
         ~redirect_uri:(Uri.of_string "https://app.test/callback")
         ~id_token_policy ())
  in
  let create policy algs =
    let external_verifiers =
      List.map (fun p -> snd (recording_verifier p)) algs
    in
    match
      Oauth_client.create ~net ~clock ~external_verifiers (google policy)
    with
    | (_ : Oauth_client.t) -> "created"
    | exception Invalid_argument message -> message
  in
  let missing name =
    "Oauth_client.create: id_token_policy lists " ^ name
    ^ ", which needs exactly one external verifier"
  in
  let listed = policy_of [ Jwk_verify.RS256; ML_DSA_65 ] in
  List.iter
    (fun (label, expected, policy, algs) ->
      check_text label expected (create policy algs))
    [
      ("default, none", "created", Jwk_verify.Policy.default, []);
      ("default, unused", "created", Jwk_verify.Policy.default, [ ml_dsa_65 ]);
      ("listed", "created", listed, [ ml_dsa_65 ]);
      ("listed, one unused", "created", listed, [ ml_dsa_44; ml_dsa_65 ]);
      ("listed, none", missing "ML-DSA-65", listed, []);
      ("listed, another", missing "ML-DSA-65", listed, [ ml_dsa_44 ]);
      ("listed, two", missing "ML-DSA-65", listed, [ ml_dsa_65; ml_dsa_65 ]);
      ( "one of three",
        missing "ML-DSA-87",
        ml_dsa_policy,
        [ ml_dsa_44; ml_dsa_65 ] );
    ]

let test_ignored_policy () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let google =
    Result.get_ok
      (Provider.google ~client_id:"id"
         ~client_secret:(Result.get_ok (Camavel.Secret.of_nonempty_token "s3"))
         ~redirect_uri:(Uri.of_string "https://app.test/callback")
         ())
  in
  let oidc =
    {
      google with
      kind = Oidc { name = "ignored"; issuer = "https://accounts.google.com" };
      provider_id = "ignored";
    }
  in
  let create config = ignore (Oauth_client.create ~net ~clock config) in
  let narrowed = policy_of [ Jwk_verify.ES384 ] in
  List.iter
    (fun (config : Provider.config) ->
      create config;
      create { config with id_token_policy = narrowed };
      (* The default is present in every record, so it does not show that the
         application expects a limit. *)
      let without_id_token =
        {
          config with
          provider_id = config.provider_id ^ "-userinfo";
          require_oidc_id_token = false;
        }
      in
      create without_id_token;
      match create { without_id_token with id_token_policy = narrowed } with
      | () -> Alcotest.fail "an ignored policy must be refused"
      | exception Invalid_argument message ->
          check_text "ignored policy"
            "Oauth_client.create: id_token_policy has no effect when \
             require_oidc_id_token is false"
            message)
    [ google; oidc ]

let test_one_provider_for_each_name () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let client_secret = Result.get_ok (Camavel.Secret.of_nonempty_token "s3") in
  let redirect_uri = Uri.of_string "https://app.test/callback" in
  let google =
    Result.get_ok
      (Provider.google ~client_id:"id" ~client_secret ~redirect_uri ())
  in
  let github =
    Result.get_ok
      (Provider.github ~client_id:"id" ~client_secret ~redirect_uri ())
  in
  let oidc ?(client_id = "id") name issuer : Provider.config =
    {
      google with
      kind = Oidc { name; issuer };
      provider_id = name;
      client_id;
      endpoints = { google.endpoints with issuer = Some issuer };
    }
  in
  let without_id_token name userinfo (config : Provider.config) =
    {
      config with
      provider_id = name;
      require_oidc_id_token = false;
      endpoints =
        {
          config.endpoints with
          userinfo_endpoint = Some (Uri.of_string userinfo);
        };
    }
  in
  let check label expected config =
    check_text label
      (if expected = "created" then expected
       else "Oauth_client.create: provider_id " ^ expected)
      (match Oauth_client.create ~net ~clock config with
      | (_ : Oauth_client.t) -> "created"
      | exception Invalid_argument message -> message)
  in
  let used name owner other =
    Printf.sprintf
      "%S is already used for %s. Give %s another name, because accounts are \
       found by this name"
      name owner other
  in
  let one = "https://one.test" and two = "https://two.test" in
  let issuer url = "the issuer " ^ url in
  let userinfo ?(token = Uri.to_string github.endpoints.token_endpoint) url =
    Printf.sprintf "the UserInfo endpoint %s with the token endpoint %s" url
      token
  in
  let local_test config =
    { config with Provider.allow_insecure_http_for_tests = true }
  in
  let with_token_endpoint url (config : Provider.config) =
    {
      config with
      endpoints = { config.endpoints with token_endpoint = Uri.of_string url };
    }
  in
  check "first" "created" (oidc "names-a" one);
  check "same provider again" "created" (oidc ~client_id:"id2" "names-a" one);
  check "another issuer"
    (used "names-a" (issuer one) (issuer two))
    (oidc "names-a" two);
  check "the first stays" "created" (oidc "names-a" one);
  check "another name" "created" (oidc "names-b" two);
  check "without ID tokens" "created"
    (without_id_token "names-c" "https://one.test/me" github);
  check "another UserInfo endpoint"
    (used "names-c"
       (userinfo "https://one.test/me")
       (userinfo "https://two.test/me"))
    (without_id_token "names-c" "https://two.test/me" github);
  check "one provider, with and without ID tokens"
    (used "names-a" (issuer one)
       (userinfo "https://one.test/me"
          ~token:(Uri.to_string google.endpoints.token_endpoint)))
    (without_id_token "names-a" "https://one.test/me" google);
  check "an issuer and a UserInfo endpoint with one URL"
    (used "names-a" (issuer one) (userinfo one))
    (without_id_token "names-a" one github);
  check "two token endpoints with one UserInfo endpoint"
    (used "names-c"
       (userinfo "https://one.test/me")
       (userinfo "https://one.test/me" ~token:"https://two.test/token"))
    (without_id_token "names-c" "https://one.test/me" github
    |> with_token_endpoint "https://two.test/token");
  List.iter
    (fun url ->
      check ("test issuer " ^ url) "created" (local_test (oidc "names-a" url));
      check
        ("test UserInfo endpoint " ^ url)
        "created"
        (without_id_token "names-a" url github
        |> with_token_endpoint url |> local_test))
    [
      "http://127.0.0.1:1001";
      "http://127.0.0.1:1002";
      "http://localhost:1003";
      "http://[::1]:1004";
    ];
  (* Only a local source is a test. A local callback is not enough. *)
  check "https issuer with a local callback"
    (used "names-a" (issuer one) (issuer two))
    (local_test
       {
         (oidc "names-a" two) with
         redirect_uri = Uri.of_string "http://localhost:8000/callback";
       });
  List.iter
    (fun url ->
      check
        ("not a test issuer " ^ url)
        (used "names-a" (issuer one) (issuer url))
        (local_test (oidc "names-a" url)))
    [
      "http://one.test";
      "http://127.0.0.1.one.test";
      "http://localhost.one.test";
      "https://localhost:1005";
    ];
  check "local issuer without the setting"
    (used "names-a" (issuer one) (issuer "http://127.0.0.1:1001"))
    (oidc "names-a" "http://127.0.0.1:1001");
  check "local UserInfo endpoint with a real token endpoint"
    (used "names-c"
       (userinfo "https://one.test/me")
       (userinfo "http://127.0.0.1:1001"))
    (local_test (without_id_token "names-c" "http://127.0.0.1:1001" github));
  check "google" "created" google;
  check "github" "created" github;
  check "two presets of one provider" "created"
    { google with provider_id = "names-google" };
  List.iter
    (fun (label, name, config) ->
      let config = { config with Provider.provider_id = name } in
      let refused = Printf.sprintf "%S belongs to a built-in provider" name in
      check label refused config;
      check
        (label ^ ", test provider")
        refused
        { config with allow_insecure_http_for_tests = true })
    [
      ("OIDC as google", "google", oidc "google" one);
      ("OIDC as github", "github", oidc "github" one);
      ("Google as github", "github", google);
      ("GitHub as google", "google", github);
    ];
  List.iter
    (fun (name, preset) ->
      match
        Provider.oidc_discover ~net ~clock ~name ~issuer:one ~client_id:"id"
          ~client_secret ~redirect_uri ()
      with
      | Ok _ -> Alcotest.failf "%S belongs to a preset" name
      | Error message ->
          check_text
            (name ^ ": before the discovery request")
            (Printf.sprintf
               "OIDC provider name %S belongs to a built-in provider. Use \
                another name, or Provider.%s"
               preset preset)
            message)
    [ ("google", "google"); ("github", "github"); (" Google ", "google") ]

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
      ( "Ps256_and_ed25519_name",
        [
          Alcotest.test_case "Wycheproof RSA and SHA-256 vectors" `Quick
            test_rsa_published_vectors;
          Alcotest.test_case "PS256 and RS256 are not interchangeable" `Quick
            test_ps256_rejections;
          Alcotest.test_case "PSS result wider than the encoded message" `Quick
            test_pss_result_width;
          Alcotest.test_case "RSA signature values 0 and 1" `Quick
            test_small_rsa_signatures;
          Alcotest.test_case "One algorithm for each RSA key" `Quick
            test_one_algorithm_for_each_rsa_key;
          Alcotest.test_case "Ed25519 and EdDSA name the same algorithm" `Quick
            test_ed25519_name;
        ] );
      ( "External_ml_dsa_verifier",
        [
          Alcotest.test_case "Accepted algorithm names" `Quick
            test_external_verifier_names;
          Alcotest.test_case "RFC 9964 examples" `Quick
            test_ml_dsa_published_examples;
          Alcotest.test_case "Policy and verifier are both needed" `Quick
            test_ml_dsa_needs_policy_and_verifier;
          Alcotest.test_case "Keys, lengths, and headers" `Quick
            test_ml_dsa_keys_and_lengths;
          Alcotest.test_case "Exceptions and cancellation" `Quick
            test_external_verifier_exceptions;
          Alcotest.test_case "Keys that a policy does not allow" `Quick
            test_ml_dsa_key_set_for_policy;
        ] );
      ( "Policy_and_input_checks",
        [
          Alcotest.test_case "Algorithm policy for every algorithm" `Quick
            test_policy;
          Alcotest.test_case "Critical headers and key IDs" `Quick
            test_token_headers;
          Alcotest.test_case "Unusable keys are skipped one at a time" `Quick
            test_skipped_keys;
          Alcotest.test_case "RSA key size" `Quick test_rsa_key_size;
          Alcotest.test_case "Repeated members in a token" `Quick
            test_repeated_token_members;
          Alcotest.test_case "Repeated members in a key or key set" `Quick
            test_repeated_key_members;
          Alcotest.test_case "key_ops values and use" `Quick
            test_key_ops_consistency;
          Alcotest.test_case "Declared algorithm of a key record" `Quick
            test_declared_alg_of_a_record;
          Alcotest.test_case "ML-DSA in a policy without a verifier" `Quick
            test_missing_external_verifier;
          Alcotest.test_case "Keys with one key ID" `Quick
            test_keys_with_one_kid;
          Alcotest.test_case "Keys of a wrong size and the limit" `Quick
            test_limit_ignores_keys_of_wrong_size;
          Alcotest.test_case "Audiences of an ID token" `Quick test_audiences;
          Alcotest.test_case "Settings for trusted audiences" `Quick
            test_trusted_audience_settings;
          Alcotest.test_case "One provider for each name" `Quick
            test_one_provider_for_each_name;
          Alcotest.test_case "A policy that would be ignored" `Quick
            test_ignored_policy;
        ] );
      ( "Key_requests",
        [
          Loopback_case.test_case "A forbidden token needs no keys" `Quick
            (with_key_requests test_forbidden_token_needs_no_keys);
          Loopback_case.test_case "Audiences of an ID token" `Quick
            (with_key_requests test_audiences_in_sign_in);
          Loopback_case.test_case "Exact subjects" `Quick
            (with_key_requests test_exact_subjects);
          Loopback_case.test_case "Size of a key set" `Quick
            (with_key_requests test_key_set_size);
          Loopback_case.test_case "RSA keys when both algorithms are allowed"
            `Quick
            (with_key_requests test_rsa_keys_for_both_algorithms);
          Loopback_case.test_case "ML-DSA through an external verifier" `Quick
            (with_key_requests test_ml_dsa_sign_in);
          Loopback_case.test_case "A key set without usable keys" `Quick
            (with_key_requests test_no_usable_keys);
          Loopback_case.test_case "A published key that cannot be used" `Quick
            (with_key_requests test_published_but_unusable_kid);
          Loopback_case.test_case "Forced requests are limited" `Quick
            (with_key_requests test_forced_refresh_limit);
          Loopback_case.test_case "Concurrent callbacks share a request" `Quick
            (with_key_requests test_concurrent_requests);
          Loopback_case.test_case "A cancelled request" `Quick
            (with_key_requests test_cancelled_request);
          Loopback_case.test_case "Cache age on both clocks" `Quick
            (with_key_requests test_cache_age);
          Loopback_case.test_case "Forced interval on both clocks" `Quick
            (with_key_requests test_forced_request_interval);
          Loopback_case.test_case "A cancelled request that fails" `Quick
            (with_key_requests test_cancelled_request_that_fails);
        ] );
      ( "Provider_flows_and_csrf",
        [
          Loopback_case.test_case
            "Default and limited policies through the Google and discovery \
             presets"
            `Quick test_policy_in_sign_in;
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
