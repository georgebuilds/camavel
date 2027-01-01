(* MIT License. Unit and Client.Fake end-to-end tests for Camavel_socialite. *)

module Http = Camavel_http
module Client = Camavel_http.Client
module Secret = Camavel_http.Secret
module Session = Camavel_http.Session
module Socialite = Camavel_socialite

let secret_exn s =
  match Secret.of_nonempty_token s with
  | Ok tok -> tok
  | Error `Empty -> failwith "unexpected empty secret"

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

let parse_form_body body =
  Uri.query_of_encoded body
  |> List.map (fun (k, vs) -> (k, match vs with v :: _ -> v | [] -> ""))

let fresh_session () =
  let store = Session.Store.in_memory () in
  Eio_main.run @@ fun env ->
  store.load_or_create ~clock:(Eio.Stdenv.clock env) ~cookie_value:None

let test_pkce_rfc7636_vector () =
  (* RFC 7636 Appendix B test vector *)
  let verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk" in
  let expected = "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM" in
  let actual = Socialite.Pkce.s256_challenge verifier in
  Alcotest.(check string) "RFC 7636 S256 challenge" expected actual;
  Alcotest.(check bool)
    "verify_s256 accepts match" true
    (Socialite.Pkce.verify_s256 ~verifier ~challenge:expected);
  Alcotest.(check bool)
    "verify_s256 rejects wrong verifier" false
    (Socialite.Pkce.verify_s256 ~verifier:(verifier ^ "x") ~challenge:expected);
  Alcotest.(check bool)
    "verify_s256 rejects wrong challenge" false
    (Socialite.Pkce.verify_s256 ~verifier ~challenge:(expected ^ "x"))

let test_pkce_generate_and_redaction () =
  let pair = Socialite.Pkce.generate () in
  let raw_verifier = Secret.expose_for_crypto pair.code_verifier in
  Alcotest.(check string)
    "challenge method is S256" "S256" pair.challenge_method;
  Alcotest.(check bool)
    "verifier length in 43..128" true
    (String.length raw_verifier >= 43 && String.length raw_verifier <= 128);
  Alcotest.(check bool)
    "challenge has no padding" false
    (String.contains pair.code_challenge '=');
  Alcotest.(check bool)
    "generated pair verifies" true
    (Socialite.Pkce.verify_s256 ~verifier:raw_verifier
       ~challenge:pair.code_challenge);
  let printed = Format.asprintf "%a" Socialite.Pkce.pp pair in
  Alcotest.(check bool)
    "pp redacts code_verifier" false
    (contains_sub ~sub:raw_verifier printed);
  Alcotest.(check bool)
    "pp contains REDACTED" true
    (contains_sub ~sub:Secret.redacted printed);
  Alcotest.check_raises "reject too-short verifier_bytes"
    (Invalid_argument
       "Camavel_socialite.Pkce.generate: verifier_bytes must be 32..96")
    (fun () -> ignore (Socialite.Pkce.generate ~verifier_bytes:16 ()));
  Alcotest.check_raises "reject too-short random_token"
    (Invalid_argument
       "Camavel_socialite.Pkce.random_token: bytes must be 16..128") (fun () ->
      ignore (Socialite.Pkce.random_token ~bytes:8 ()))

let test_pkce_qcheck_property () =
  let prop =
    QCheck.Test.make ~count:200 ~name:"pkce s256 roundtrip"
      QCheck.(string_size (Gen.int_range 43 128))
      (fun verifier ->
        let challenge = Socialite.Pkce.s256_challenge verifier in
        String.length challenge = 43
        && (not (String.contains challenge '='))
        && (not (String.contains challenge '+'))
        && (not (String.contains challenge '/'))
        && Socialite.Pkce.verify_s256 ~verifier ~challenge)
  in
  QCheck.Test.check_exn prop

let test_provider_validation_and_redaction () =
  let secret = secret_exn "super_secret_oauth_client_key_7788" in
  let google =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"google-client-1"
         ~client_secret:secret
         ~redirect_uri:
           (Uri.of_string "https://app.example.test/auth/google/callback")
         ())
  in
  Alcotest.(check string) "google id" "google" (Socialite.Provider.id google);
  Alcotest.(check bool) "google pkce" true (Socialite.Provider.pkce google);
  Alcotest.(check bool)
    "google send_nonce" true
    (Socialite.Provider.send_nonce google);
  let printed = Format.asprintf "%a" Socialite.Provider.pp google in
  Alcotest.(check bool)
    "Provider.pp never prints client_secret" false
    (contains_sub ~sub:"super_secret_oauth_client_key_7788" printed);
  Alcotest.(check bool)
    "Provider.pp includes REDACTED" true
    (contains_sub ~sub:Secret.redacted printed);

  (* Reject insecure http:// redirect_uri by default *)
  (match
     Socialite.Provider.google ~client_id:"g" ~client_secret:secret
       ~redirect_uri:(Uri.of_string "http://localhost:3000/callback")
       ()
   with
  | Error msg ->
      Alcotest.(check bool)
        "mentions https://" true
        (contains_sub ~sub:"https://" msg)
  | Ok _ -> Alcotest.fail "expected https:// enforcement");

  (* Allow http:// when explicitly opted in for tests *)
  (match
     Socialite.Provider.google ~client_id:"g" ~client_secret:secret
       ~redirect_uri:(Uri.of_string "http://localhost:3000/callback")
       ~allow_insecure_http_for_tests:true ()
   with
  | Ok _ -> ()
  | Error msg -> Alcotest.fail ("expected allow_insecure_http_for_tests: " ^ msg));

  (* Reject invalid slug, empty client_id, and URI fragment *)
  (match
     Socialite.Provider.custom ~id:"Bad Slug!" ~client_id:"cid"
       ~client_secret:secret
       ~redirect_uri:(Uri.of_string "https://app.example.test/cb")
       ~authorization_endpoint:(Uri.of_string "https://idp.example.test/auth")
       ~token_endpoint:(Uri.of_string "https://idp.example.test/token")
       ~userinfo_endpoint:(Uri.of_string "https://idp.example.test/userinfo")
       ()
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected invalid slug rejection");

  match
    Socialite.Provider.github ~client_id:"gh" ~client_secret:secret
      ~redirect_uri:(Uri.of_string "https://app.example.test/cb#frag")
      ()
  with
  | Error msg ->
      Alcotest.(check bool)
        "mentions fragment" true
        (contains_sub ~sub:"fragment" msg)
  | Ok _ -> Alcotest.fail "expected URI fragment rejection"

let test_sanitize_redirect_to () =
  Alcotest.(check (option string))
    "valid path" (Some "/account?tab=games#top")
    (Socialite.sanitize_redirect_to "/account?tab=games#top");
  Alcotest.(check (option string))
    "reject scheme-relative" None
    (Socialite.sanitize_redirect_to "//evil.example/steal");
  Alcotest.(check (option string))
    "reject absolute URL" None
    (Socialite.sanitize_redirect_to "https://evil.example/steal");
  Alcotest.(check (option string))
    "reject backslash" None
    (Socialite.sanitize_redirect_to "/\\evil.example");
  Alcotest.(check (option string))
    "reject CRLF" None
    (Socialite.sanitize_redirect_to "/ok\r\nLocation: https://evil.example");
  Alcotest.(check (option string))
    "reject empty" None
    (Socialite.sanitize_redirect_to "")

let id_token_of claims =
  let encode text =
    Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet text
  in
  String.concat "."
    [
      encode {|{"alg":"RS256"}|};
      encode (Yojson.Safe.to_string claims);
      encode "signature";
    ]

let with_warnings f =
  let warnings = ref [] in
  let previous = Logs.reporter () in
  Logs.set_reporter
    {
      report =
        (fun src level ~over k message ->
          message @@ fun ?header:_ ?tags:_ fmt ->
          Format.kasprintf
            (fun text ->
              if level = Logs.Warning then
                warnings := (Logs.Src.name src, text) :: !warnings;
              over ();
              k ())
            fmt);
    };
  Fun.protect ~finally:(fun () -> Logs.set_reporter previous) @@ fun () ->
  let result = f () in
  (result, List.rev !warnings)

let test_exact_user_ids () =
  let client_secret = secret_exn "ids-secret" in
  let redirect_uri = Uri.of_string "https://app.example.test/cb" in
  let google =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"g" ~client_secret ~redirect_uri ())
  in
  let github =
    Result.get_ok
      (Socialite.Provider.github ~client_id:"g" ~client_secret ~redirect_uri
         ~fetch_emails:false ())
  in
  (* ["user <id>"] or the error, and the number of warnings. *)
  let fetch provider claim ?id_token user_id =
    let fake = Client.Fake.make () in
    Client.Fake.stub fake ~meth:Http.Method.GET
      ~url_exact:(Uri.to_string (Socialite.Provider.userinfo_endpoint provider))
      (fun _ ->
        Client.Fake.Respond
          (Client.Fake.json_response (`Assoc [ (claim, user_id) ])));
    let tokens =
      Socialite.Token.of_yojson
        (`Assoc
           (("access_token", `String "access-token-value")
           ::
           (match id_token with
           | None -> []
           | Some token -> [ ("id_token", `String token) ])))
      |> Result.get_ok
    in
    let result, warnings =
      with_warnings @@ fun () ->
      Socialite.fetch_user
        (Socialite.create ~client:(Client.Fake.client fake) provider)
        tokens
    in
    List.iter
      (fun (src, text) ->
        Alcotest.(check string) "log source" "camavel.socialite" src;
        List.iter
          (fun part ->
            Alcotest.(check bool)
              ("the warning contains " ^ part)
              true
              (contains_sub ~sub:part text))
          [ Socialite.Provider.id provider; "Subject identifiers" ];
        Alcotest.(check bool)
          "the warning does not contain the ID" false
          (contains_sub ~sub:"uid-7" text))
      warnings;
    ( (match result with
      | Ok user -> Printf.sprintf "user %S" user.provider_user_id
      | Error err -> Socialite.error_to_string err),
      List.length warnings )
  in
  let check label expected actual =
    Alcotest.(check (pair string int)) label expected actual
  in
  let token sub = id_token_of (`Assoc [ ("sub", sub) ]) in
  let text s = `String s in
  let oidc ?id_token sub = fetch google "sub" ?id_token sub in
  let failed message = ("OAuth userinfo fetch failed: " ^ message, 0) in
  let blank =
    failed "google userinfo response has a missing, empty, or blank 'sub' claim"
  in
  check "plain" ("user \"uid-7\"", 0) (oidc (text "uid-7"));
  check "plain, same ID token" ("user \"uid-7\"", 0)
    (oidc (text "uid-7") ~id_token:(token (text "uid-7")));
  check "a number without an ID token" ("user \"7\"", 0) (oidc (`Int 7));
  check "inner space" ("user \"uid-7 b\"", 0) (oidc (text "uid-7 b"));
  List.iter
    (fun id ->
      let accepted = (Printf.sprintf "user %S" id, 1) in
      check "outer whitespace" accepted (oidc (text id));
      check "outer whitespace, same ID token" accepted
        (oidc (text id) ~id_token:(token (text id)));
      check "outer whitespace, GitHub format" accepted
        (fetch github "id" (text id)))
    [ " uid-7"; "uid-7 "; "\tuid-7\n" ];
  List.iter
    (fun id ->
      check (Printf.sprintf "blank %S" id) blank (oidc (text id));
      check
        (Printf.sprintf "blank %S, GitHub format" id)
        (failed
           "GitHub /user response has a missing, empty, or blank 'id' field")
        (fetch github "id" (text id)))
    [ ""; " "; "\t\n" ];
  let different =
    failed
      "The userinfo response is for another user than the ID token: the 'sub' \
       claims are different"
  in
  List.iter
    (fun (userinfo, id_token) ->
      check
        (Printf.sprintf "%S and %S" userinfo id_token)
        different
        (oidc (text userinfo) ~id_token:(token (text id_token))))
    [
      ("uid-7", "uid-8");
      ("uid-7 ", "uid-7");
      ("uid-7", " uid-7");
      ("uid-7", "UID-7");
    ];
  let unreadable =
    failed
      "The provider sent an ID token without a readable 'sub' claim, so the \
       userinfo response cannot be compared with it"
  in
  List.iter
    (fun (label, id_token) ->
      check label unreadable (oidc (text "uid-7") ~id_token))
    [
      ("not a token", "opaque");
      ("five parts", "a.b.c.d.e");
      ("not Base64", "e30.!!.sig");
      ("not JSON", "e30.YWJj.sig");
      ("not an object", "e30.W10.sig");
      ("without sub", id_token_of (`Assoc []));
      ("blank sub", token (text " "));
      ("number", token (`Int 7));
      ( "repeated sub",
        id_token_of (`Assoc [ ("sub", text "uid-7"); ("sub", text "uid-7") ]) );
    ]

(* [Token.t] has one [None] for an absent ID token, so these responses go through
   the token request as well. *)
let test_id_token_responses () =
  let client_secret = secret_exn "responses-secret" in
  let redirect_uri = Uri.of_string "https://app.example.test/cb" in
  let google =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"g" ~client_secret ~redirect_uri ())
  in
  let github =
    Result.get_ok
      (Socialite.Provider.github ~client_id:"g" ~client_secret ~redirect_uri
         ~fetch_emails:false ())
  in
  let custom_parser =
    Result.get_ok
      (Socialite.Provider.custom ~id:"responses" ~client_id:"g" ~client_secret
         ~redirect_uri
         ~authorization_endpoint:(Uri.of_string "https://idp.example.test/auth")
         ~token_endpoint:(Uri.of_string "https://idp.example.test/token")
         ~userinfo_endpoint:(Uri.of_string "https://idp.example.test/me")
         ~userinfo_mode:
           (Custom_parser
              (fun ~provider json ->
                Socialite.Provider.parse_oidc_userinfo ~provider json))
         ())
  in
  let sign_in provider id_token userinfo =
    let fake = Client.Fake.make () in
    let respond meth endpoint fields =
      Client.Fake.stub fake ~meth ~url_exact:(Uri.to_string endpoint) (fun _ ->
          Client.Fake.Respond (Client.Fake.json_response (`Assoc fields)))
    in
    respond Http.Method.POST
      (Socialite.Provider.token_endpoint provider)
      (("access_token", `String "access-token-value") :: id_token);
    respond Http.Method.GET
      (Socialite.Provider.userinfo_endpoint provider)
      userinfo;
    let t = Socialite.create ~client:(Client.Fake.client fake) provider in
    let code_verifier = (Socialite.Pkce.generate ()).code_verifier in
    match
      Result.bind
        (Socialite.exchange_code t ~code:"code" ~code_verifier ())
        (Socialite.fetch_user t)
    with
    | Ok user -> Printf.sprintf "user %S" user.provider_user_id
    | Error err -> Socialite.error_to_string err
  in
  let check label expected actual =
    Alcotest.(check string) label expected actual
  in
  let text s = `String s in
  let uid = [ ("sub", text "uid-7") ] in
  let token claims = ("id_token", text (id_token_of (`Assoc claims))) in
  check "no ID token" "user \"uid-7\"" (sign_in google [] uid);
  check "ID token" "user \"uid-7\"" (sign_in google [ token uid ] uid);
  List.iter
    (fun (label, id_token) ->
      check label
        "OAuth token exchange failed: The token response has an 'id_token' \
         that is not a single, non-empty string"
        (sign_in google id_token uid);
      (* These do not read the ID token. *)
      check (label ^ ", GitHub") "user \"7\""
        (sign_in github id_token [ ("id", `Int 7) ]);
      check
        (label ^ ", custom parser")
        "user \"uid-7\""
        (sign_in custom_parser id_token uid))
    [
      ("empty", [ ("id_token", text "") ]);
      ("blank", [ ("id_token", text " ") ]);
      ("null", [ ("id_token", `Null) ]);
      ("number", [ ("id_token", `Int 1) ]);
      ("object", [ ("id_token", `Assoc uid) ]);
      ("repeated", [ token uid; token uid ]);
      ("null, then a token", [ ("id_token", `Null); token uid ]);
    ];
  let repeated =
    "OAuth userinfo fetch failed: google userinfo response repeats the 'sub' \
     claim"
  in
  List.iter
    (fun (label, userinfo) ->
      check label repeated (sign_in google [] userinfo);
      check
        (label ^ ", with an ID token")
        repeated
        (sign_in google [ token uid ] userinfo))
    [
      ("two subjects", uid @ [ ("sub", text "uid-8") ]);
      ("one subject twice", uid @ uid);
      ("null first", ("sub", `Null) :: uid);
    ];
  check "number without an ID token" "user \"7\""
    (sign_in google [] [ ("sub", `Int 7) ]);
  check "number with an ID token"
    "OAuth userinfo fetch failed: The provider sent an ID token, so the 'sub' \
     claim of the userinfo response must be a string"
    (sign_in google [ token [ ("sub", text "7") ] ] [ ("sub", `Int 7) ]);
  check "large number without an ID token" "user \"123456789012345678901234\""
    (sign_in google [] [ ("sub", `Intlit "123456789012345678901234") ])

let test_google_end_to_end_with_client_fake () =
  let now_ref = ref 1_700_000_000.0 in
  let fake = Client.Fake.make () in
  let client_secret = secret_exn "google_secret_991122" in
  let provider =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"google-app-id" ~client_secret
         ~redirect_uri:
           (Uri.of_string "https://hashbrowns.app/auth/google/callback")
         ~extra_auth_params:[ ("prompt", "select_account") ]
         ())
  in
  let socialite =
    Socialite.create ~client:(Client.Fake.client fake)
      ~now:(fun () -> !now_ref)
      provider
  in
  let session = fresh_session () in
  (* Begin authorization with extra_params trying to overwrite reserved 'state' *)
  let resp =
    Socialite.redirect socialite ~session
      ~extra_params:
        [ ("state", "attacker-fixed-state"); ("access_type", "offline") ]
      ~redirect_to:"/games/scroller/configure" ()
  in
  Alcotest.(check int) "redirect status 302" 302 (Http.Response.status resp);
  Alcotest.(check (option string))
    "Cache-Control no-store" (Some "no-store, private")
    (Http.Response.header resp "cache-control");
  let loc =
    match Http.Response.header resp "location" with
    | Some s -> Uri.of_string s
    | None -> Alcotest.fail "missing Location header"
  in
  let state =
    match Uri.get_query_param loc "state" with
    | Some s -> s
    | None -> Alcotest.fail "missing state param"
  in
  let challenge =
    match Uri.get_query_param loc "code_challenge" with
    | Some s -> s
    | None -> Alcotest.fail "missing code_challenge param"
  in
  let expected_nonce =
    match Uri.get_query_param loc "nonce" with
    | Some s -> s
    | None -> Alcotest.fail "missing nonce param"
  in
  Alcotest.(check bool)
    "extra_params cannot overwrite state" true
    (state <> "attacker-fixed-state");
  Alcotest.(check (option string))
    "code_challenge_method is S256" (Some "S256")
    (Uri.get_query_param loc "code_challenge_method");
  Alcotest.(check (option string))
    "provider extra param preserved" (Some "select_account")
    (Uri.get_query_param loc "prompt");
  Alcotest.(check (option string))
    "call-site extra param preserved" (Some "offline")
    (Uri.get_query_param loc "access_type");

  (* Stub Google token endpoint and assert PKCE code_verifier matches challenge *)
  Client.Fake.stub fake ~meth:Http.Method.POST
    ~url_exact:"https://oauth2.googleapis.com/token" (fun req ->
      let fields = parse_form_body req.body in
      let verifier =
        match List.assoc_opt "code_verifier" fields with
        | Some v -> v
        | None -> Alcotest.fail "missing code_verifier in token POST"
      in
      Alcotest.(check bool)
        "token POST code_verifier matches S256 challenge" true
        (Socialite.Pkce.verify_s256 ~verifier ~challenge);
      Alcotest.(check (option string))
        "grant_type" (Some "authorization_code")
        (List.assoc_opt "grant_type" fields);
      Alcotest.(check (option string))
        "code" (Some "google_auth_code_42")
        (List.assoc_opt "code" fields);
      Alcotest.(check (option string))
        "client_id" (Some "google-app-id")
        (List.assoc_opt "client_id" fields);
      Alcotest.(check (option string))
        "client_secret" (Some "google_secret_991122")
        (List.assoc_opt "client_secret" fields);
      Client.Fake.Respond
        (Client.Fake.json_response
           (`Assoc
              [
                ("access_token", `String "ya29.fake_google_access_token");
                ("token_type", `String "Bearer");
                ("expires_in", `Int 3599);
                ("refresh_token", `String "1//fake_refresh_token");
                ( "id_token",
                  `String
                    (id_token_of (`Assoc [ ("sub", `String "109876543210") ]))
                );
                ("scope", `String "openid email profile");
              ])));

  (* Stub Google userinfo endpoint *)
  Client.Fake.stub fake ~meth:Http.Method.GET
    ~url_exact:"https://openidconnect.googleapis.com/v1/userinfo" (fun req ->
      Alcotest.(check (option string))
        "bearer header on userinfo"
        (Some "Bearer ya29.fake_google_access_token")
        (Http.Headers.get req.headers "authorization");
      Client.Fake.Respond
        (Client.Fake.json_response
           (`Assoc
              [
                ("sub", `String "109876543210");
                ("email", `String "george@example.test");
                ("email_verified", `Bool true);
                ("name", `String "George Fernandez");
                ("picture", `String "https://lh3.googleusercontent.com/a/avatar");
              ])));

  (* Advance 30s (within TTL) and handle callback *)
  now_ref := !now_ref +. 30.0;
  let callback_req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/callback?code=google_auth_code_42&state=%s"
         (Uri.pct_encode state))
  in
  let res =
    match Socialite.handle_callback socialite ~session callback_req with
    | Ok r -> r
    | Error err ->
        Alcotest.fail
          ("unexpected callback error: " ^ Socialite.error_to_string err)
  in
  Alcotest.(check string) "provider" "google" res.user.provider;
  Alcotest.(check string) "sub" "109876543210" res.user.provider_user_id;
  Alcotest.(check (option string))
    "email" (Some "george@example.test") res.user.email;
  Alcotest.(check bool) "email_verified" true res.user.email_verified;
  Alcotest.(check (option string))
    "name" (Some "George Fernandez") res.user.name;
  Alcotest.(check (option string))
    "avatar_url" (Some "https://lh3.googleusercontent.com/a/avatar")
    res.user.avatar_url;
  Alcotest.(check (option string))
    "redirect_to" (Some "/games/scroller/configure") res.redirect_to;
  Alcotest.(check (option string)) "nonce" (Some expected_nonce) res.nonce;
  Alcotest.(check (option int))
    "expires_in_s" (Some 3599) res.tokens.expires_in_s;
  let tok_printed = Format.asprintf "%a" Socialite.Token.pp res.tokens in
  Alcotest.(check bool)
    "Token.pp redacts access_token" false
    (contains_sub ~sub:"ya29.fake_google_access_token" tok_printed);
  Alcotest.(check bool)
    "Token.pp redacts refresh_token" false
    (contains_sub ~sub:"1//fake_refresh_token" tok_printed);
  Alcotest.(check int)
    "2 outbound HTTP requests recorded" 2
    (List.length (Client.Fake.recorded fake));

  (* Replay of the exact same callback must fail with Missing_pending_state and 0 new HTTP calls *)
  (match Socialite.handle_callback socialite ~session callback_req with
  | Error Socialite.Missing_pending_state -> ()
  | Error err ->
      Alcotest.fail
        ("expected Missing_pending_state on replay, got: "
        ^ Socialite.error_to_string err)
  | Ok _ -> Alcotest.fail "replay attack unexpectedly succeeded");
  Alcotest.(check int)
    "no additional HTTP requests on replay" 2
    (List.length (Client.Fake.recorded fake))

let test_github_end_to_end_verified_and_unverified_emails () =
  let fake = Client.Fake.make () in
  let provider =
    Result.get_ok
      (Socialite.Provider.github ~client_id:"gh-client-1"
         ~client_secret:(secret_exn "gh_secret_12345")
         ~redirect_uri:
           (Uri.of_string "https://app.example.test/auth/github/callback")
         ())
  in
  let socialite = Socialite.create ~client:(Client.Fake.client fake) provider in
  let session = fresh_session () in
  let auth = Socialite.authorization_url socialite ~session () in
  Alcotest.(check (option string)) "github does not emit nonce" None auth.nonce;

  Client.Fake.stub fake ~meth:Http.Method.POST
    ~url_exact:"https://github.com/login/oauth/access_token" (fun req ->
      Alcotest.(check (option string))
        "Accept JSON header sent to GitHub" (Some "application/json")
        (Http.Headers.get req.headers "accept");
      Alcotest.(check bool)
        "User-Agent sent to GitHub" true
        (Option.is_some (Http.Headers.get req.headers "user-agent"));
      Client.Fake.Respond
        (Client.Fake.json_response
           (`Assoc
              [
                ("access_token", `String "gho_fake_token_abc");
                ("token_type", `String "bearer");
                ("scope", `String "read:user,user:email");
              ])));
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://api.github.com/user"
    (`Assoc
       [
         ("id", `Int 424242);
         ("login", `String "georgebuilds");
         ("name", `Null);
         ("email", `Null);
         ("avatar_url", `String "https://avatars.githubusercontent.com/u/424242");
       ]);
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://api.github.com/user/emails"
    (`List
       [
         `Assoc
           [
             ("email", `String "secondary@example.test");
             ("primary", `Bool false);
             ("verified", `Bool true);
           ];
         `Assoc
           [
             ("email", `String "primary@example.test");
             ("primary", `Bool true);
             ("verified", `Bool true);
           ];
       ]);

  let cb_req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/github/callback?code=gh_code_1&state=%s"
         (Uri.pct_encode auth.state))
  in
  let res =
    Result.get_ok (Socialite.handle_callback socialite ~session cb_req)
  in
  Alcotest.(check string) "github id" "424242" res.user.provider_user_id;
  Alcotest.(check (option string))
    "github name falls back to login" (Some "georgebuilds") res.user.name;
  Alcotest.(check (option string))
    "github nickname is login" (Some "georgebuilds") res.user.nickname;
  Alcotest.(check (option string))
    "github primary verified email" (Some "primary@example.test") res.user.email;
  Alcotest.(check bool) "github email_verified" true res.user.email_verified;

  (* Now verify unverified primary email is NEVER marked verified *)
  Client.Fake.reset fake;
  Client.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_exact:"https://github.com/login/oauth/access_token"
    (`Assoc [ ("access_token", `String "gho_token_2") ]);
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://api.github.com/user"
    (`Assoc [ ("id", `Int 99); ("login", `String "unverified_user") ]);
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://api.github.com/user/emails"
    (`List
       [
         `Assoc
           [
             ("email", `String "unverified@example.test");
             ("primary", `Bool true);
             ("verified", `Bool false);
           ];
       ]);
  let auth2 = Socialite.authorization_url socialite ~session () in
  let cb_req2 =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/github/callback?code=gh_code_2&state=%s"
         (Uri.pct_encode auth2.state))
  in
  let res2 =
    Result.get_ok (Socialite.handle_callback socialite ~session cb_req2)
  in
  Alcotest.(check (option string))
    "unverified primary email returned" (Some "unverified@example.test")
    res2.user.email;
  Alcotest.(check bool)
    "unverified primary email has email_verified=false" false
    res2.user.email_verified;

  (* fetch_emails:false skips /user/emails and leaves email_verified=false *)
  Client.Fake.reset fake;
  let gh_no_emails =
    Result.get_ok
      (Socialite.Provider.github ~client_id:"gh-client-1"
         ~client_secret:(secret_exn "gh_secret_12345")
         ~redirect_uri:
           (Uri.of_string "https://app.example.test/auth/github/callback")
         ~fetch_emails:false ())
  in
  let s_no_emails =
    Socialite.create ~client:(Client.Fake.client fake) gh_no_emails
  in
  Client.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_exact:"https://github.com/login/oauth/access_token"
    (`Assoc [ ("access_token", `String "gho_token_3") ]);
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://api.github.com/user"
    (`Assoc
       [
         ("id", `Int 100);
         ("login", `String "public_mail");
         ("email", `String "public@example.test");
       ]);
  let auth3 = Socialite.authorization_url s_no_emails ~session () in
  let cb_req3 =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/github/callback?code=gh_code_3&state=%s"
         (Uri.pct_encode auth3.state))
  in
  let res3 =
    Result.get_ok (Socialite.handle_callback s_no_emails ~session cb_req3)
  in
  Alcotest.(check (option string))
    "public email fallback" (Some "public@example.test") res3.user.email;
  Alcotest.(check bool)
    "public /user email is never marked verified" false res3.user.email_verified;
  Alcotest.(check int)
    "only 2 HTTP calls when fetch_emails=false" 2
    (List.length (Client.Fake.recorded fake))

let test_custom_provider_basic_auth_and_parser () =
  let fake = Client.Fake.make () in
  let custom_parser ~provider raw =
    match raw with
    | `Assoc fields -> (
        match List.assoc_opt "account_uid" fields with
        | Some (`String uid) ->
            Ok
              {
                Socialite.User.provider;
                provider_user_id = uid;
                email = Some "custom@acme.test";
                email_verified = true;
                name = Some "Acme User";
                nickname = None;
                avatar_url = None;
                raw;
              }
        | _ -> Error "missing account_uid")
    | _ -> Error "expected object"
  in
  let provider =
    Result.get_ok
      (Socialite.Provider.custom ~id:"acme-sso" ~client_id:"acme-client"
         ~client_secret:(secret_exn "acme-basic-secret")
         ~redirect_uri:(Uri.of_string "https://app.example.test/auth/acme/cb")
         ~authorization_endpoint:
           (Uri.of_string "https://sso.acme.test/oauth/authorize")
         ~token_endpoint:(Uri.of_string "https://sso.acme.test/oauth/token")
         ~userinfo_endpoint:(Uri.of_string "https://sso.acme.test/oauth/me")
         ~token_auth_method:Socialite.Provider.Basic_auth
         ~userinfo_mode:(Socialite.Provider.Custom_parser custom_parser) ())
  in
  let socialite = Socialite.create ~client:(Client.Fake.client fake) provider in
  let session = fresh_session () in
  let auth = Socialite.authorization_url socialite ~session () in

  Client.Fake.stub fake ~meth:Http.Method.POST
    ~url_exact:"https://sso.acme.test/oauth/token" (fun req ->
      let auth_hdr = Http.Headers.get req.headers "authorization" in
      Alcotest.(check bool)
        "Basic auth header sent" true
        (match auth_hdr with
        | Some h -> String.starts_with ~prefix:"Basic " h
        | None -> false);
      let fields = parse_form_body req.body in
      Alcotest.(check (option string))
        "client_secret omitted from form body under Basic_auth" None
        (List.assoc_opt "client_secret" fields);
      Client.Fake.Respond
        (Client.Fake.json_response
           (`Assoc [ ("access_token", `String "acme_tok_1") ])));
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://sso.acme.test/oauth/me"
    (`Assoc [ ("account_uid", `String "uid_9001") ]);

  let req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/acme/cb?code=acme_code&state=%s"
         (Uri.pct_encode auth.state))
  in
  let res = Result.get_ok (Socialite.handle_callback socialite ~session req) in
  Alcotest.(check string) "custom provider id" "acme-sso" res.user.provider;
  Alcotest.(check string) "custom uid" "uid_9001" res.user.provider_user_id

let test_callback_security_failures () =
  let now_ref = ref 1_700_000_000.0 in
  let fake = Client.Fake.make () in
  let google =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"g-id"
         ~client_secret:(secret_exn "g-sec")
         ~redirect_uri:(Uri.of_string "https://app.example.test/auth/google/cb")
         ())
  in
  let github =
    Result.get_ok
      (Socialite.Provider.github ~client_id:"gh-id"
         ~client_secret:(secret_exn "gh-sec")
         ~redirect_uri:(Uri.of_string "https://app.example.test/auth/github/cb")
         ())
  in
  let s_google =
    Socialite.create ~client:(Client.Fake.client fake)
      ~now:(fun () -> !now_ref)
      ~state_ttl_s:300 google
  in
  let s_github =
    Socialite.create ~client:(Client.Fake.client fake)
      ~now:(fun () -> !now_ref)
      ~state_ttl_s:300 github
  in
  let session = fresh_session () in

  (* 1. State mismatch consumes state and makes 0 HTTP requests *)
  let _auth = Socialite.authorization_url s_google ~session () in
  let bad_state_req =
    Http.Request.make_test Http.Method.GET
      "/auth/google/cb?code=abc&state=wrong_state_value"
  in
  (match Socialite.handle_callback s_google ~session bad_state_req with
  | Error Socialite.State_mismatch -> ()
  | other ->
      Alcotest.fail
        ("expected State_mismatch, got: "
        ^
        match other with
        | Ok _ -> "Ok"
        | Error e -> Socialite.error_to_string e));
  Alcotest.(check int)
    "0 HTTP requests on state mismatch" 0
    (List.length (Client.Fake.recorded fake));
  (* Verify state was consumed on mismatch *)
  (match Socialite.verify_callback s_google ~session bad_state_req with
  | Error Socialite.Missing_pending_state -> ()
  | _ -> Alcotest.fail "expected pending state to be consumed after mismatch");

  (* 2. Provider mismatch *)
  let auth_gh = Socialite.authorization_url s_github ~session () in
  let cross_req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/cb?code=abc&state=%s"
         (Uri.pct_encode auth_gh.state))
  in
  (match Socialite.handle_callback s_google ~session cross_req with
  | Error
      (Socialite.Provider_mismatch { expected = "google"; actual = "github" })
    ->
      ()
  | _ -> Alcotest.fail "expected Provider_mismatch");

  (* 3. Expired pending state *)
  let auth_exp = Socialite.authorization_url s_google ~session () in
  now_ref := !now_ref +. 301.0;
  let exp_req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/cb?code=abc&state=%s"
         (Uri.pct_encode auth_exp.state))
  in
  (match Socialite.handle_callback s_google ~session exp_req with
  | Error Socialite.Expired_pending_state -> ()
  | _ -> Alcotest.fail "expected Expired_pending_state");

  (* 4. Provider denied *)
  let _auth_den = Socialite.authorization_url s_google ~session () in
  let denied_req =
    Http.Request.make_test Http.Method.GET
      "/auth/google/cb?error=access_denied&error_description=User+declined"
  in
  (match Socialite.handle_callback s_google ~session denied_req with
  | Error
      (Socialite.Provider_denied
         { error = "access_denied"; description = Some "User declined" }) ->
      ()
  | _ -> Alcotest.fail "expected Provider_denied");

  (* 5. Missing authorization code *)
  let auth_nocode = Socialite.authorization_url s_google ~session () in
  let nocode_req =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/cb?state=%s"
         (Uri.pct_encode auth_nocode.state))
  in
  (match Socialite.handle_callback s_google ~session nocode_req with
  | Error Socialite.Missing_authorization_code -> ()
  | _ -> Alcotest.fail "expected Missing_authorization_code");

  (* 6. Corrupted session JSON *)
  Session.put session ~key:Socialite.default_session_key "{not valid json";
  (match Socialite.verify_callback s_google ~session nocode_req with
  | Error (Socialite.Invalid_pending_state _) -> ()
  | _ -> Alcotest.fail "expected Invalid_pending_state");

  Alcotest.(check int)
    "0 HTTP requests across all pre-exchange failures" 0
    (List.length (Client.Fake.recorded fake))

let test_error_secret_redaction () =
  let fake = Client.Fake.make () in
  let raw_client_secret = "ultra_secret_client_value_5555" in
  let raw_access_token = "ultra_secret_access_token_6666" in
  let provider =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"g-redact"
         ~client_secret:(secret_exn raw_client_secret)
         ~redirect_uri:(Uri.of_string "https://app.example.test/auth/google/cb")
         ())
  in
  let socialite = Socialite.create ~client:(Client.Fake.client fake) provider in
  let session = fresh_session () in
  let auth = Socialite.authorization_url socialite ~session () in
  let raw_verifier =
    match auth.pkce with
    | Some p -> Secret.expose_for_crypto p.code_verifier
    | None -> Alcotest.fail "expected pkce"
  in

  (* Token error echoing secrets must be redacted *)
  Client.Fake.stub fake ~meth:Http.Method.POST
    ~url_exact:"https://oauth2.googleapis.com/token" (fun _req ->
      Client.Fake.Respond
        (Client.Fake.json_response ~status:Http.Status.bad_request
           (`Assoc
              [
                ("error", `String "invalid_grant");
                ( "error_description",
                  `String
                    (Printf.sprintf "bad secret=%s verifier=%s"
                       raw_client_secret raw_verifier) );
              ])));
  let cb1 =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/cb?code=c1&state=%s"
         (Uri.pct_encode auth.state))
  in
  (match Socialite.handle_callback socialite ~session cb1 with
  | Error (Socialite.Token_exchange_failed msg) ->
      Alcotest.(check bool)
        "client_secret redacted in token error" false
        (contains_sub ~sub:raw_client_secret msg);
      Alcotest.(check bool)
        "code_verifier redacted in token error" false
        (contains_sub ~sub:raw_verifier msg);
      Alcotest.(check bool)
        "REDACTED marker present" true
        (contains_sub ~sub:Secret.redacted msg)
  | _ -> Alcotest.fail "expected Token_exchange_failed");

  (* Userinfo error echoing access_token must be redacted *)
  Client.Fake.reset fake;
  Client.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_exact:"https://oauth2.googleapis.com/token"
    (`Assoc [ ("access_token", `String raw_access_token) ]);
  Client.Fake.stub fake ~meth:Http.Method.GET
    ~url_exact:"https://openidconnect.googleapis.com/v1/userinfo" (fun _req ->
      Client.Fake.Respond
        (Client.Fake.json_response ~status:Http.Status.unauthorized
           (`Assoc
              [
                ("error", `String "invalid_token");
                ("error_description", `String ("rejected " ^ raw_access_token));
              ])));
  let auth2 = Socialite.authorization_url socialite ~session () in
  let cb2 =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/auth/google/cb?code=c2&state=%s"
         (Uri.pct_encode auth2.state))
  in
  match Socialite.handle_callback socialite ~session cb2 with
  | Error (Socialite.Userinfo_failed msg) ->
      Alcotest.(check bool)
        "access_token redacted in userinfo error" false
        (contains_sub ~sub:raw_access_token msg);
      Alcotest.(check bool)
        "REDACTED marker present" true
        (contains_sub ~sub:Secret.redacted msg)
  | _ -> Alcotest.fail "expected Userinfo_failed"

let test_one_provider_for_each_id () =
  let client = Client.Fake.client (Client.Fake.make ()) in
  let client_secret = secret_exn "names-secret" in
  let redirect_uri = Uri.of_string "https://app.example.test/cb" in
  let custom ?(scheme = "https") ?(client_id = "names") ?token_endpoint
      ?(redirect_uri = redirect_uri) ?(test = scheme = "http") id host =
    let endpoint path =
      Uri.of_string (Printf.sprintf "%s://%s/%s" scheme host path)
    in
    let token_endpoint =
      Option.fold ~none:(endpoint "token") ~some:Uri.of_string token_endpoint
    in
    Socialite.Provider.custom ~id ~client_id ~client_secret ~redirect_uri
      ~authorization_endpoint:(endpoint "auth") ~token_endpoint
      ~userinfo_endpoint:(endpoint "me") ~allow_insecure_http_for_tests:test ()
  in
  let create provider =
    match Socialite.create ~client (Result.get_ok provider) with
    | (_ : Socialite.t) -> "created"
    | exception Invalid_argument message -> message
  in
  let check label expected provider =
    Alcotest.(check string) label expected (create provider)
  in
  check "first" "created" (custom "names-a" "one.example.test");
  check "same provider again" "created"
    (custom ~client_id:"other" "names-a" "one.example.test");
  let refused ?token_endpoint base =
    Printf.sprintf
      "Camavel_socialite.create: provider id \"names-a\" is already used for \
       the userinfo endpoint https://one.example.test/me with the token \
       endpoint https://one.example.test/token. Give the userinfo endpoint \
       %s/me with the token endpoint %s another id, because accounts are found \
       by this id"
      base
      (Option.value ~default:(base ^ "/token") token_endpoint)
  in
  check "another provider"
    (refused "https://two.example.test")
    (custom "names-a" "two.example.test");
  let token_endpoint = "https://two.example.test/token" in
  check "two token endpoints with one userinfo endpoint"
    (refused "https://one.example.test" ~token_endpoint)
    (custom ~token_endpoint "names-a" "one.example.test");
  check "another provider with a local callback"
    (refused "https://two.example.test")
    (custom ~test:true
       ~redirect_uri:(Uri.of_string "http://localhost:8000/cb")
       "names-a" "two.example.test");
  List.iter
    (fun host ->
      check
        ("http on another host " ^ host)
        (refused (Uri.to_string (Uri.of_string ("http://" ^ host))))
        (custom ~scheme:"http" "names-a" host))
    [ "one.example.test"; "127.0.0.1.example.test" ];
  check "https on a local address"
    (refused "https://localhost:1001")
    (custom ~test:true "names-a" "localhost:1001");
  check "local userinfo endpoint with a real token endpoint"
    (refused "http://127.0.0.1:1001" ~token_endpoint)
    (custom ~scheme:"http" ~token_endpoint "names-a" "127.0.0.1:1001");
  check "another id" "created" (custom "names-b" "two.example.test");
  List.iter
    (fun host ->
      check ("test provider " ^ host) "created"
        (custom ~scheme:"http" "names-a" host))
    [ "127.0.0.1:1001"; "127.0.0.1:1002"; "localhost:1003"; "[::1]:1004" ];
  List.iter
    (fun id ->
      match custom id "one.example.test" with
      | Ok _ -> Alcotest.failf "%S belongs to a preset" id
      | Error message ->
          Alcotest.(check bool)
            (id ^ ": the error says why")
            true
            (contains_sub ~sub:"belongs to a built-in provider" message))
    [ "google"; "github"; " google " ];
  check "preset" "created"
    (Socialite.Provider.github ~client_id:"gh" ~client_secret ~redirect_uri ());
  (* GitHub Enterprise uses the preset with its own endpoints. *)
  Alcotest.(check bool)
    "github.com and GitHub Enterprise together" true
    (String.starts_with
       ~prefix:"Camavel_socialite.create: provider id \"github\" is already"
       (create
          (Socialite.Provider.github ~client_id:"ghe" ~client_secret
             ~redirect_uri
             ~userinfo_endpoint:
               (Uri.of_string "https://ghe.example.test/api/v3/user")
             ())))

let test_oidc_strict_email_verified () =
  let json_string_true =
    `Assoc
      [
        ("sub", `String "u1");
        ("email", `String "a@example.test");
        ("email_verified", `String "true");
      ]
  in
  let u =
    Result.get_ok
      (Socialite.Provider.parse_oidc_userinfo ~provider:"google"
         json_string_true)
  in
  Alcotest.(check bool)
    "non-boolean email_verified string is treated as false" false
    u.email_verified;
  let json_missing_email =
    `Assoc [ ("sub", `String "u2"); ("email_verified", `Bool true) ]
  in
  let u2 =
    Result.get_ok
      (Socialite.Provider.parse_oidc_userinfo ~provider:"google"
         json_missing_email)
  in
  Alcotest.(check bool)
    "email_verified cannot be true when email is absent" false u2.email_verified;
  let json_given_family =
    `Assoc
      [
        ("sub", `String "u3");
        ("given_name", `String "Ada");
        ("family_name", `String "Lovelace");
      ]
  in
  let u3 =
    Result.get_ok
      (Socialite.Provider.parse_oidc_userinfo ~provider:"google"
         json_given_family)
  in
  Alcotest.(check (option string))
    "name composed from given_name + family_name" (Some "Ada Lovelace") u3.name

let test_custom_fetcher_no_pkce_and_200_oauth_error () =
  let fake = Client.Fake.make () in
  let provider =
    Result.get_ok
      (Socialite.Provider.custom ~id:"custom-idp" ~client_id:"cid-2"
         ~client_secret:(secret_exn "sec-2")
         ~redirect_uri:(Uri.of_string "https://app.example.test/cb")
         ~authorization_endpoint:(Uri.of_string "https://idp.example.test/auth")
         ~token_endpoint:(Uri.of_string "https://idp.example.test/token")
         ~userinfo_endpoint:(Uri.of_string "https://idp.example.test/me")
         ~pkce:false
         ~userinfo_mode:
           (Socialite.Provider.Custom_fetcher
              (fun ~client ~tokens ->
                match
                  Client.get client ~bearer_token:tokens.access_token
                    "https://idp.example.test/custom-profile"
                with
                | Error e -> Error (Client.error_to_string e)
                | Ok resp -> (
                    match Client.response_json resp with
                    | Error e -> Error (Client.error_to_string e)
                    | Ok raw ->
                        Ok
                          {
                            Socialite.User.provider = "custom-idp";
                            provider_user_id = "cf-1";
                            email = Some "cf@example.test";
                            email_verified = true;
                            name = Some "Custom Fetcher";
                            nickname = None;
                            avatar_url = None;
                            raw;
                          })))
         ())
  in
  let socialite = Socialite.create ~client:(Client.Fake.client fake) provider in
  let session = fresh_session () in
  let auth = Socialite.authorization_url socialite ~session () in
  Alcotest.(check bool) "pkce disabled" true (Option.is_none auth.pkce);
  Alcotest.(check (option string))
    "no code_challenge when pkce=false" None
    (Uri.get_query_param auth.url "code_challenge");

  (* GitHub-style HTTP 200 OAuth error payload *)
  Client.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_exact:"https://idp.example.test/token"
    (`Assoc
       [
         ("error", `String "bad_verification_code");
         ("error_description", `String "The code passed is incorrect.");
       ]);
  let cb_err =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/cb?code=bad&state=%s" (Uri.pct_encode auth.state))
  in
  (match Socialite.handle_callback socialite ~session cb_err with
  | Error (Socialite.Token_exchange_failed msg) ->
      Alcotest.(check bool)
        "reports RFC 6749 error from HTTP 200 payload" true
        (contains_sub ~sub:"bad_verification_code" msg)
  | _ -> Alcotest.fail "expected Token_exchange_failed on HTTP 200 OAuth error");

  (* Verify Custom_fetcher success and clear_pending *)
  Client.Fake.reset fake;
  Client.Fake.stub fake ~meth:Http.Method.POST
    ~url_exact:"https://idp.example.test/token" (fun req ->
      let fields = parse_form_body req.body in
      Alcotest.(check (option string))
        "no code_verifier when pkce=false" None
        (List.assoc_opt "code_verifier" fields);
      Client.Fake.Respond
        (Client.Fake.json_response
           (`Assoc
              [
                ("access_token", `String "tok_custom_99");
                ("expires_in", `String "7200");
              ])));
  Client.Fake.stub_json fake ~meth:Http.Method.GET
    ~url_exact:"https://idp.example.test/custom-profile"
    (`Assoc [ ("ok", `Bool true) ]);
  let auth2 = Socialite.authorization_url socialite ~session () in
  let cb_ok =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/cb?code=good&state=%s" (Uri.pct_encode auth2.state))
  in
  let res =
    Result.get_ok (Socialite.handle_callback socialite ~session cb_ok)
  in
  Alcotest.(check string) "custom fetcher uid" "cf-1" res.user.provider_user_id;
  Alcotest.(check (option int))
    "string expires_in parsed" (Some 7200) res.tokens.expires_in_s;

  (* clear_pending removes session state cleanly *)
  let auth3 = Socialite.authorization_url socialite ~session () in
  Socialite.clear_pending socialite ~session;
  let cb_cleared =
    Http.Request.make_test Http.Method.GET
      (Printf.sprintf "/cb?code=c3&state=%s" (Uri.pct_encode auth3.state))
  in
  match Socialite.verify_callback socialite ~session cb_cleared with
  | Error Socialite.Missing_pending_state -> ()
  | _ -> Alcotest.fail "expected Missing_pending_state after clear_pending"

let test_error_messages_and_create_validation () =
  let errors : Socialite.error list =
    [
      Socialite.Provider_denied { error = "access_denied"; description = None };
      Socialite.Provider_denied
        { error = "access_denied"; description = Some "user said no" };
      Socialite.Missing_pending_state;
      Socialite.Invalid_pending_state "bad json";
      Socialite.Expired_pending_state;
      Socialite.State_mismatch;
      Socialite.Provider_mismatch { expected = "google"; actual = "github" };
      Socialite.Missing_authorization_code;
      Socialite.Token_exchange_failed "network";
      Socialite.Userinfo_failed "profile";
    ]
  in
  List.iter
    (fun err ->
      let msg = Socialite.error_to_string err in
      Alcotest.(check bool)
        "error message non-empty" true
        (String.length msg > 0);
      Alcotest.(check bool)
        "error pp matches" true
        (String.length (Format.asprintf "%a" Socialite.pp_error err) > 0))
    errors;
  let provider =
    Result.get_ok
      (Socialite.Provider.google ~client_id:"g"
         ~client_secret:(secret_exn "create_validation_secret_1234567890")
         ~redirect_uri:(Uri.of_string "https://app.example.test/auth/google/cb")
         ())
  in
  let fake = Client.Fake.make () in
  let client = Client.Fake.client fake in
  let raises label f =
    match f () with
    | _ -> Alcotest.fail (label ^ " was accepted")
    | exception Invalid_argument _ -> ()
  in
  raises "state ttl too small" (fun () ->
      ignore (Socialite.create ~client ~state_ttl_s:29 provider));
  raises "state ttl too large" (fun () ->
      ignore (Socialite.create ~client ~state_ttl_s:3601 provider));
  raises "empty session key" (fun () ->
      ignore (Socialite.create ~client ~session_key:"" provider));
  raises "empty user agent" (fun () ->
      ignore (Socialite.create ~client ~user_agent:"" provider));
  raises "control user agent" (fun () ->
      ignore (Socialite.create ~client ~user_agent:"bad\001agent" provider));
  let client = Socialite.create ~client ~state_ttl_s:60 provider in
  Alcotest.(check string)
    "provider accessor" "google"
    (Socialite.Provider.id (Socialite.provider client))

let () =
  Alcotest.run "camavel_socialite"
    [
      ( "pkce",
        [
          Alcotest.test_case "RFC 7636 Appendix B S256 vector" `Quick
            test_pkce_rfc7636_vector;
          Alcotest.test_case "generate, verify, and redaction" `Quick
            test_pkce_generate_and_redaction;
          Alcotest.test_case "QCheck S256 property" `Quick
            test_pkce_qcheck_property;
        ] );
      ( "provider",
        [
          Alcotest.test_case "presets, https enforcement, and redaction" `Quick
            test_provider_validation_and_redaction;
          Alcotest.test_case "sanitize_redirect_to open-redirect defense" `Quick
            test_sanitize_redirect_to;
          Alcotest.test_case "One provider for each ID" `Quick
            test_one_provider_for_each_id;
          Alcotest.test_case "Exact user IDs" `Quick test_exact_user_ids;
          Alcotest.test_case "ID token responses" `Quick test_id_token_responses;
          Alcotest.test_case "OIDC strict email_verified semantics" `Quick
            test_oidc_strict_email_verified;
          Alcotest.test_case "error messages and create validation" `Quick
            test_error_messages_and_create_validation;
        ] );
      ( "oauth_flows",
        [
          Alcotest.test_case "Google OIDC end-to-end with Client.Fake + replay"
            `Quick test_google_end_to_end_with_client_fake;
          Alcotest.test_case
            "GitHub OAuth end-to-end verified/unverified emails" `Quick
            test_github_end_to_end_verified_and_unverified_emails;
          Alcotest.test_case "Custom provider with Basic_auth and Custom_parser"
            `Quick test_custom_provider_basic_auth_and_parser;
          Alcotest.test_case
            "Callback security failures (state, provider, TTL, denied, code)"
            `Quick test_callback_security_failures;
          Alcotest.test_case
            "Error secret redaction (client_secret, PKCE, token)" `Quick
            test_error_secret_redaction;
          Alcotest.test_case
            "Custom_fetcher, pkce=false, HTTP 200 OAuth error, and \
             clear_pending"
            `Quick test_custom_fetcher_no_pkce_and_200_oauth_error;
        ] );
    ]
