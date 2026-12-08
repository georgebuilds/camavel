module Http = Camavel_http
module Webhook_sig = Http.Webhook_sig

let raw_secret = "0123456789abcdef0123456789abcdef"
let other_raw_secret = "fedcba9876543210fedcba9876543210"
let secret () = Result.get_ok (Http.Secret.decode_app_key raw_secret)

let other_secret () =
  Result.get_ok (Http.Secret.decode_app_key other_raw_secret)

let timestamp = 1_700_000_000L
let body = {|{"id":"evt_test","type":"payment_intent.succeeded"}|}

let vector_hex =
  "9fcf72ecab9835d686f4440001c6d5c766b4c06bcd0cc3d367a26ae00f34d275"

let vector_header = "t=1700000000,v1=" ^ vector_hex

let error_name = function
  | `Missing_header -> "missing_header"
  | `Malformed_header -> "malformed_header"
  | `Stale_timestamp _ -> "stale_timestamp"
  | `Future_timestamp _ -> "future_timestamp"
  | `Invalid_signature -> "invalid_signature"

let check_ok label = function
  | Ok () -> ()
  | Error err -> Alcotest.failf "%s: unexpected %s" label (error_name err)

let check_error label expected = function
  | Ok () -> Alcotest.fail (label ^ ": expected " ^ expected)
  | Error actual -> Alcotest.(check string) label expected (error_name actual)

let verify ?(now = timestamp) ?tolerance_s header body =
  Webhook_sig.verify ~secret:(secret ()) ~now ?tolerance_s ~header:(Some header)
    body

let verify_optional ?(now = timestamp) ?tolerance_s header body =
  Webhook_sig.verify ~secret:(secret ()) ~now ?tolerance_s ~header body

let test_fixed_vector_and_roundtrip () =
  Alcotest.(check string)
    "independent HMAC-SHA256 vector" vector_hex
    (Webhook_sig.signature_hex ~secret:(secret ()) ~timestamp ~body);
  Alcotest.(check string)
    "complete Stripe-style header" vector_header
    (Webhook_sig.sign ~secret:(secret ()) ~timestamp ~body);
  check_ok "fixed vector verifies" (verify vector_header body);
  check_ok "lower tolerance boundary is inclusive"
    (verify ~now:(Int64.sub timestamp 300L) vector_header body);
  check_ok "upper tolerance boundary is inclusive"
    (verify ~now:(Int64.add timestamp 300L) vector_header body)

let test_tampering () =
  check_error "changed body" "invalid_signature"
    (verify vector_header (body ^ " "));
  check_error "changed timestamp within the window" "invalid_signature"
    (verify ~now:(Int64.add timestamp 1L)
       ("t=1700000001,v1=" ^ vector_hex)
       body);
  check_error "wrong secret" "invalid_signature"
    (Webhook_sig.verify ~secret:(other_secret ()) ~now:timestamp
       ~header:(Some vector_header) body)

let test_timestamp_window () =
  check_error "stale timestamp" "stale_timestamp"
    (verify ~now:(Int64.add timestamp 301L) vector_header body);
  check_error "future timestamp" "future_timestamp"
    (verify ~now:(Int64.sub timestamp 301L) vector_header body);
  check_ok "wider tolerance accepts a stale timestamp"
    (verify ~now:(Int64.add timestamp 301L) ~tolerance_s:600 vector_header body);
  check_ok "wider tolerance accepts a future timestamp"
    (verify ~now:(Int64.sub timestamp 301L) ~tolerance_s:600 vector_header body);
  check_error "zero tolerance rejects one second old" "stale_timestamp"
    (verify ~now:(Int64.add timestamp 1L) ~tolerance_s:0 vector_header body);
  check_ok "zero tolerance accepts the exact timestamp"
    (verify ~tolerance_s:0 vector_header body);
  match verify ~now:(Int64.add timestamp 301L) vector_header body with
  | Error (`Stale_timestamp { timestamp = ts; now; tolerance_s }) ->
      Alcotest.(check int64) "stale detail timestamp" timestamp ts;
      Alcotest.(check int64) "stale detail now" (Int64.add timestamp 301L) now;
      Alcotest.(check int) "stale detail tolerance" 300 tolerance_s
  | _ -> Alcotest.fail "stale timestamp details: expected Stale_timestamp"

let test_header_errors () =
  check_error "missing header" "missing_header" (verify_optional None body);
  let malformed label value =
    check_error label "malformed_header" (verify value body)
  in
  malformed "empty header" "";
  malformed "garbage header" "garbage";
  malformed "missing timestamp" ("v1=" ^ vector_hex);
  malformed "missing signature" "t=1700000000";
  malformed "non-decimal timestamp" ("t=abc,v1=" ^ vector_hex);
  malformed "non-canonical timestamp" ("t=01700000000,v1=" ^ vector_hex);
  malformed "duplicate timestamp" ("t=1700000000,t=1700000000,v1=" ^ vector_hex);
  malformed "non-hex signature" "t=1700000000,v1=not*hex";
  malformed "short signature" ("t=1700000000,v1=" ^ String.sub vector_hex 0 62);
  malformed "long signature" ("t=1700000000,v1=" ^ vector_hex ^ "0");
  malformed "empty element" ("t=1700000000,,v1=" ^ vector_hex);
  malformed "wrong separator" ("t=1700000000;v1=" ^ vector_hex)

let test_multiple_signatures () =
  let other_hex =
    Webhook_sig.signature_hex ~secret:(other_secret ()) ~timestamp ~body
  in
  check_ok "first of two v1 values matches"
    (verify ("t=1700000000,v1=" ^ other_hex ^ ",v1=" ^ vector_hex) body);
  check_ok "second of two v1 values matches"
    (verify ("t=1700000000,v1=" ^ vector_hex ^ ",v1=" ^ other_hex) body);
  check_ok "whitespace around pairs is ignored"
    (verify ("t=1700000000, v1=" ^ vector_hex ^ " , v1=" ^ other_hex) body);
  check_ok "unknown scheme keys are ignored"
    (verify ("t=1700000000,v0=" ^ other_hex ^ ",v1=" ^ vector_hex) body);
  check_error "no v1 value matches" "invalid_signature"
    (verify ("t=1700000000,v1=" ^ other_hex ^ ",v1=" ^ String.make 64 '0') body)

let test_request_integration () =
  let request ?(headers = [ ("Stripe-Signature", vector_header) ]) body =
    Http.Request.make_test ~headers ~body Http.Method.POST "/webhooks/stripe"
  in
  check_ok "Stripe-Signature request"
    (Webhook_sig.verify_request ~secret:(secret ()) ~now:timestamp
       (request body));
  check_error "tampered request body" "invalid_signature"
    (Webhook_sig.verify_request ~secret:(secret ()) ~now:timestamp
       (request (body ^ " ")));
  check_error "missing request header" "missing_header"
    (Webhook_sig.verify_request ~secret:(secret ()) ~now:timestamp
       (request ~headers:[] body));
  check_ok "custom header name"
    (Webhook_sig.verify_request ~secret:(secret ()) ~now:timestamp
       ~header_name:"X-Webhook-Signature"
       (request ~headers:[ ("X-Webhook-Signature", vector_header) ] body))

let test_default_clock () =
  let now = Int64.of_float (Unix.gettimeofday ()) in
  let header = Webhook_sig.sign ~secret:(secret ()) ~timestamp:now ~body in
  check_ok "default now uses the current clock"
    (Webhook_sig.verify ~secret:(secret ()) ~header:(Some header) body)

let test_configuration_validation () =
  let raises label fn =
    match fn () with
    | _ -> Alcotest.fail (label ^ ": expected Invalid_argument")
    | exception Invalid_argument _ -> ()
  in
  raises "negative tolerance" (fun () ->
      Webhook_sig.verify ~secret:(secret ()) ~tolerance_s:(-1)
        ~header:(Some vector_header) body
      |> ignore);
  raises "negative request tolerance before a missing header" (fun () ->
      Http.Request.make_test Http.Method.POST "/webhooks/stripe"
      |> Webhook_sig.verify_request ~secret:(secret ()) ~tolerance_s:(-1)
      |> ignore)

let () =
  Alcotest.run "test_webhook_sig"
    [
      ( "Webhook_sig",
        [
          Alcotest.test_case "fixed vector and roundtrip" `Quick
            test_fixed_vector_and_roundtrip;
          Alcotest.test_case "tampering and wrong secret" `Quick test_tampering;
          Alcotest.test_case "timestamp tolerance window" `Quick
            test_timestamp_window;
          Alcotest.test_case "header errors" `Quick test_header_errors;
          Alcotest.test_case "multiple signatures" `Quick
            test_multiple_signatures;
          Alcotest.test_case "request integration" `Quick
            test_request_integration;
          Alcotest.test_case "default clock" `Quick test_default_clock;
          Alcotest.test_case "configuration validation" `Quick
            test_configuration_validation;
        ] );
    ]
