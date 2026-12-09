(* MIT License. Unit and property tests for strict bearer header parsing. *)

let check_error expected = function
  | Error actual -> Alcotest.(check bool) "same error" true (actual = expected)
  | Ok _ -> Alcotest.fail "expected an error"

let check_token expected = function
  | Ok actual -> Alcotest.(check string) "bearer token" expected actual
  | Error err ->
      Alcotest.failf "unexpected error: %s"
        (Camavel_sanctum.Bearer.error_to_string err)

let check_option_token expected = function
  | Ok (Some actual) -> Alcotest.(check string) "bearer token" expected actual
  | Ok None -> Alcotest.fail "expected a bearer token, got none"
  | Error err ->
      Alcotest.failf "unexpected error: %s"
        (Camavel_sanctum.Bearer.error_to_string err)

let test_scheme_case () =
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "Bearer abc");
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "bearer abc");
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "BEARER abc");
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "BeArEr abc")

let test_spaces () =
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "Bearer  abc");
  check_token "abc" (Camavel_sanctum.Bearer.parse_header_value "Bearer    abc");
  check_error `Malformed
    (Camavel_sanctum.Bearer.parse_header_value "Bearer\tabc");
  check_error `Malformed
    (Camavel_sanctum.Bearer.parse_header_value "Bearer abc def")

let test_empty_and_scheme () =
  check_error `Empty_value (Camavel_sanctum.Bearer.parse_header_value "Bearer ");
  check_error `Empty_value
    (Camavel_sanctum.Bearer.parse_header_value "Bearer     ");
  check_error `Invalid_scheme
    (Camavel_sanctum.Bearer.parse_header_value "Basic abc");
  check_error `Malformed (Camavel_sanctum.Bearer.parse_header_value "Bearer")

let test_length () =
  let token_256 = String.make 256 'a' in
  let token_257 = String.make 257 'a' in
  check_token token_256
    (Camavel_sanctum.Bearer.parse_header_value ("Bearer " ^ token_256));
  check_error `Token_too_long
    (Camavel_sanctum.Bearer.parse_header_value ("Bearer " ^ token_257))

let test_headers () =
  Alcotest.(check bool)
    "absent" true
    (match Camavel_sanctum.Bearer.of_headers [] with
    | Ok None -> true
    | _ -> false);
  Alcotest.(check bool)
    "other scheme" true
    (match
       Camavel_sanctum.Bearer.of_headers [ ("Authorization", "Basic abc") ]
     with
    | Ok None -> true
    | _ -> false);
  check_option_token "abc"
    (Camavel_sanctum.Bearer.of_headers [ ("authorization", "Bearer abc") ]);
  check_error `Repeated_header
    (Camavel_sanctum.Bearer.of_headers
       [ ("Authorization", "Bearer abc"); ("authorization", "Bearer def") ])

let test_request () =
  let request headers =
    Camavel_http.Request.make_test ~headers Camavel_http.Method.GET "/"
  in
  check_option_token "abc"
    (Camavel_sanctum.Bearer.of_request
       (request [ ("Authorization", "Bearer abc") ]));
  Alcotest.(check bool)
    "absent request" true
    (match Camavel_sanctum.Bearer.of_request (request []) with
    | Ok None -> true
    | _ -> false)

let property_case_and_spaces =
  QCheck.Test.make ~count:100
    ~name:"scheme case and spacing do not change the token"
    QCheck.(
      pair nat_small (string_size ~gen:(Gen.char_range 'a' 'z') (Gen.return 32)))
    (fun (n, token) ->
      let scheme =
        match abs n mod 5 with
        | 0 -> "Bearer"
        | 1 -> "bearer"
        | 2 -> "BEARER"
        | 3 -> "BeArEr"
        | _ -> "bEaReR"
      in
      let spaces = String.make (1 + (abs n mod 4)) ' ' in
      match
        Camavel_sanctum.Bearer.parse_header_value (scheme ^ spaces ^ token)
      with
      | Ok parsed -> String.equal parsed token
      | Error _ -> false)

let test_property_case_and_spaces () =
  QCheck.Test.check_exn property_case_and_spaces

let () =
  Alcotest.run "camavel_sanctum bearer"
    [
      ( "bearer",
        [
          Alcotest.test_case "scheme case" `Quick test_scheme_case;
          Alcotest.test_case "spaces" `Quick test_spaces;
          Alcotest.test_case "empty and scheme" `Quick test_empty_and_scheme;
          Alcotest.test_case "length" `Quick test_length;
          Alcotest.test_case "header list" `Quick test_headers;
          Alcotest.test_case "request" `Quick test_request;
        ] );
      ( "property",
        [
          Alcotest.test_case "case and spaces" `Quick
            test_property_case_and_spaces;
        ] );
    ]
