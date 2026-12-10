(* MIT License. Credential attribute, bearer detection, and rate key tests. *)

module Http = Camavel_http
module Request = Camavel_http.Request

let user_id =
  match
    Camavel_shared.Ids.User_id.of_string "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90"
  with
  | Ok id -> id
  | Error _ -> assert false

let principal : Http.Session.Principal.t =
  {
    user_id;
    email = "credential@example.test";
    email_verified_at = Some "2026-01-01T00:00:00Z";
  }

let expires_at = Option.get (Ptime.of_float_s 1_800_000_000.0)

let credential : Camavel_sanctum.Credential.t =
  {
    token_id = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e91";
    lookup_id = "0123456789ab";
    principal;
    abilities = [ "posts:read" ];
    expires_at;
  }

let make_request ?(headers = []) () =
  Request.make_test ~headers Camavel_shared.Route.Method.GET "/api/posts"

let test_attribute_round_trip () =
  let req = make_request () in
  Alcotest.(check bool)
    "absent by default" true
    (Option.is_none (Camavel_sanctum.Credential.get req));
  let with_credential = Camavel_sanctum.Credential.attach req credential in
  let found = Option.get (Camavel_sanctum.Credential.get with_credential) in
  Alcotest.(check bool)
    "equal" true
    (Camavel_sanctum.Credential.equal credential found);
  Alcotest.(check (option string))
    "principal" (Some "credential@example.test")
    (Option.map
       (fun (p : Http.Session.Principal.t) -> p.email)
       (Camavel_sanctum.Credential.principal with_credential));
  Alcotest.(check (option (list string)))
    "abilities" (Some [ "posts:read" ])
    (Camavel_sanctum.Credential.abilities with_credential);
  Alcotest.(check (option string))
    "lookup id" (Some "0123456789ab")
    (Camavel_sanctum.Credential.lookup_id with_credential);
  let printed = Format.asprintf "%a" Camavel_sanctum.Credential.pp found in
  Alcotest.(check bool)
    "printer names the handle" true
    (String.length printed > 0 && not (String.contains printed '\000'))

let test_bearer_request () =
  let check label expected headers =
    Alcotest.(check bool)
      label expected
      (Camavel_sanctum.Middleware.bearer_request (make_request ~headers ()))
  in
  check "no header" false [];
  check "other scheme" false [ ("Authorization", "Basic dXNlcjpwYXNz") ];
  check "bearer" true [ ("Authorization", "Bearer abc") ];
  check "lowercase scheme" true [ ("Authorization", "bearer abc") ];
  check "empty value" true [ ("Authorization", "Bearer ") ];
  check "repeated header" true
    [ ("Authorization", "Bearer one"); ("Authorization", "Bearer two") ]

let test_rate_key_by () =
  let extractor = Camavel_sanctum.Rate.key_by () in
  let guest = make_request () in
  (match extractor guest with
  | `Key key ->
      Alcotest.(check bool)
        "guest falls back to ip" true
        (String.starts_with ~prefix:"ip:" key)
  | `Bypass -> Alcotest.fail "guest must not bypass");
  let with_credential =
    Camavel_sanctum.Credential.attach (make_request ()) credential
  in
  match extractor with_credential with
  | `Key key ->
      Alcotest.(check string) "token keys by lookup id" "token:0123456789ab" key
  | `Bypass -> Alcotest.fail "credential must not bypass"

let () =
  Alcotest.run "camavel_sanctum credential"
    [
      ( "credential",
        [
          Alcotest.test_case "attribute round trip" `Quick
            test_attribute_round_trip;
          Alcotest.test_case "bearer detection" `Quick test_bearer_request;
          Alcotest.test_case "rate key" `Quick test_rate_key_by;
        ] );
    ]
