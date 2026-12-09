(* MIT License. Unit and property tests for token generation and parsing. *)

let () = Mirage_crypto_rng_unix.use_default ()

let check_error expected = function
  | Error actual -> Alcotest.(check bool) "same error" true (actual = expected)
  | Ok _ -> Alcotest.fail "expected an error"

let contains_substring ~needle haystack =
  let n = String.length needle in
  let h = String.length haystack in
  let rec loop i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else loop (i + 1)
  in
  n = 0 || loop 0

let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let test_generate_round_trip () =
  let token = Camavel_sanctum.Token.generate () in
  let plain = Camavel_sanctum.Token.plain token in
  let raw = Camavel_sanctum.Token.Plain.reveal plain in
  Alcotest.(check int) "full length" 69 (String.length raw);
  Alcotest.(check bool)
    "default prefix" true
    (String.starts_with ~prefix:"cmv_pat_" raw);
  Alcotest.(check int)
    "lookup id length" 12
    (String.length (Camavel_sanctum.Token.lookup_id token));
  Alcotest.(check int)
    "checksum length" 6
    (String.length (Camavel_sanctum.Token.checksum token));
  Alcotest.(check int)
    "hash length" 64
    (String.length (Camavel_sanctum.Token.hash token));
  Alcotest.(check bool)
    "hash is lowercase hex" true
    (String.for_all is_hex (Camavel_sanctum.Token.hash token));
  match Camavel_sanctum.Token.parse raw with
  | Error err ->
      Alcotest.failf "parse failed: %s"
        (Camavel_sanctum.Token.error_to_string err)
  | Ok parsed ->
      Alcotest.(check bool)
        "same lookup id" true
        (String.equal
           (Camavel_sanctum.Token.lookup_id token)
           (Camavel_sanctum.Token.lookup_id parsed));
      Alcotest.(check bool)
        "same hash" true
        (String.equal
           (Camavel_sanctum.Token.hash token)
           (Camavel_sanctum.Token.hash parsed));
      Alcotest.(check bool)
        "same checksum" true
        (String.equal
           (Camavel_sanctum.Token.checksum token)
           (Camavel_sanctum.Token.checksum parsed));
      Alcotest.(check bool)
        "equal token" true
        (Camavel_sanctum.Token.equal token parsed)

let test_custom_prefix () =
  let token = Camavel_sanctum.Token.generate ~prefix:"acme_api_" () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  Alcotest.(check bool)
    "custom prefix" true
    (String.starts_with ~prefix:"acme_api_" raw);
  match Camavel_sanctum.Token.parse ~prefix:"acme_api_" raw with
  | Ok parsed ->
      Alcotest.(check string)
        "prefix" "acme_api_"
        (Camavel_sanctum.Token.prefix parsed)
  | Error err ->
      Alcotest.failf "custom prefix parse failed: %s"
        (Camavel_sanctum.Token.error_to_string err)

let test_wrong_prefix () =
  let token = Camavel_sanctum.Token.generate () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  let altered = "xxxxxxx_" ^ String.sub raw 8 (String.length raw - 8) in
  check_error `Invalid_prefix (Camavel_sanctum.Token.parse altered)

let test_wrong_length () =
  let token = Camavel_sanctum.Token.generate () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  let shortened = String.sub raw 0 (String.length raw - 1) in
  check_error `Invalid_length (Camavel_sanctum.Token.parse shortened)

let test_bad_characters () =
  let token = Camavel_sanctum.Token.generate () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  let chars = Bytes.of_string raw in
  Bytes.set chars 20 '-';
  check_error `Invalid_characters
    (Camavel_sanctum.Token.parse (Bytes.to_string chars))

let test_bad_checksum () =
  let token = Camavel_sanctum.Token.generate () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  let last = raw.[String.length raw - 1] in
  let replacement = if last = 'A' then 'B' else 'A' in
  let altered =
    String.sub raw 0 (String.length raw - 1) ^ String.make 1 replacement
  in
  check_error `Bad_checksum (Camavel_sanctum.Token.parse altered)

let test_too_long () =
  check_error `Token_too_long
    (Camavel_sanctum.Token.parse (String.make 300 'a'))

let test_prefix_validation () =
  Alcotest.(check bool)
    "valid default" true
    (match Camavel_sanctum.Token.validate_prefix "cmv_pat_" with
    | Ok _ -> true
    | Error _ -> false);
  Alcotest.(check bool)
    "rejects uppercase" true
    (match Camavel_sanctum.Token.validate_prefix "CMV_pat_" with
    | Error `Invalid_prefix -> true
    | Ok _ -> false);
  Alcotest.(check bool)
    "rejects hyphen" true
    (match Camavel_sanctum.Token.validate_prefix "cmv-pat_" with
    | Error `Invalid_prefix -> true
    | Ok _ -> false);
  Alcotest.(check bool)
    "rejects empty" true
    (match Camavel_sanctum.Token.validate_prefix "" with
    | Error `Invalid_prefix -> true
    | Ok _ -> false)

let test_plain_redaction () =
  let token = Camavel_sanctum.Token.generate () in
  let plain = Camavel_sanctum.Token.plain token in
  let raw = Camavel_sanctum.Token.Plain.reveal plain in
  let secret = String.sub raw 20 43 in
  let rendered = Format.asprintf "%a" Camavel_sanctum.Token.Plain.pp plain in
  Alcotest.(check string) "pp redacts" "<REDACTED>" rendered;
  Alcotest.(check string)
    "show redacts" "<REDACTED>"
    (Camavel_sanctum.Token.Plain.show plain);
  Alcotest.(check bool)
    "token pp has no secret" false
    (contains_substring ~needle:secret
       (Format.asprintf "%a" Camavel_sanctum.Token.pp token));
  Alcotest.(check string)
    "token show redacts" "<REDACTED>"
    (Camavel_sanctum.Token.show token);
  Alcotest.(check bool)
    "plain equality" true
    (Camavel_sanctum.Token.Plain.equal plain plain)

let test_errors_do_not_echo_secret () =
  let token = Camavel_sanctum.Token.generate () in
  let raw =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  let secret = String.sub raw 20 43 in
  match Camavel_sanctum.Token.parse (raw ^ "x") with
  | Ok _ -> Alcotest.fail "expected a length error"
  | Error err ->
      let rendered = Camavel_sanctum.Token.error_to_string err in
      Alcotest.(check bool)
        "error does not echo the secret" false
        (contains_substring ~needle:secret rendered)

let property_round_trip =
  QCheck.Test.make ~count:100 ~name:"generated tokens parse back" QCheck.unit
    (fun () ->
      let token = Camavel_sanctum.Token.generate () in
      let raw =
        Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
      in
      match Camavel_sanctum.Token.parse raw with
      | Ok parsed ->
          String.equal
            (Camavel_sanctum.Token.hash token)
            (Camavel_sanctum.Token.hash parsed)
      | Error _ -> false)

let test_property_round_trip () = QCheck.Test.check_exn property_round_trip

let () =
  Alcotest.run "camavel_sanctum token"
    [
      ( "token",
        [
          Alcotest.test_case "generate round trip" `Quick
            test_generate_round_trip;
          Alcotest.test_case "custom prefix" `Quick test_custom_prefix;
          Alcotest.test_case "wrong prefix" `Quick test_wrong_prefix;
          Alcotest.test_case "wrong length" `Quick test_wrong_length;
          Alcotest.test_case "bad characters" `Quick test_bad_characters;
          Alcotest.test_case "bad checksum" `Quick test_bad_checksum;
          Alcotest.test_case "too long" `Quick test_too_long;
          Alcotest.test_case "prefix validation" `Quick test_prefix_validation;
          Alcotest.test_case "plain redaction" `Quick test_plain_redaction;
          Alcotest.test_case "errors do not echo secrets" `Quick
            test_errors_do_not_echo_secret;
        ] );
      ( "property",
        [ Alcotest.test_case "round trip" `Quick test_property_round_trip ] );
    ]
