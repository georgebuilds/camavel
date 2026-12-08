module Http = Camavel_http
module Signed_url = Http.Signed_url

let raw_key = "0123456789abcdef0123456789abcdef"
let other_raw_key = "fedcba9876543210fedcba9876543210"
let key () = Result.get_ok (Http.Secret.decode_app_key raw_key)
let other_key () = Result.get_ok (Http.Secret.decode_app_key other_raw_key)

let error_name = function
  | `Malformed -> "malformed"
  | `Invalid_signature -> "invalid_signature"
  | `Expired -> "expired"

let check_ok label = function
  | Ok () -> ()
  | Error err -> Alcotest.failf "%s: unexpected %s" label (error_name err)

let check_error label expected = function
  | Ok () -> Alcotest.fail (label ^ ": expected " ^ error_name expected)
  | Error actual ->
      Alcotest.(check string) label (error_name expected) (error_name actual)

let add_query key value target =
  Uri.add_query_param' (Uri.of_string target) (key, value) |> Uri.to_string

let replace_query key value target =
  Uri.remove_query_param (Uri.of_string target) key |> fun uri ->
  Uri.add_query_param' uri (key, value) |> Uri.to_string

let signature_of target =
  match Uri.get_query_param (Uri.of_string target) "signature" with
  | Some signature -> signature
  | None -> Alcotest.fail "missing signature"

let expected_vector =
  "https://example.test/storage/hero%20face.png?a=1&a=2&empty=&z=last&expires=1700000060&signature=BrcEi5DUXFNClWLzgQS2NX1fKohPWh6wWINbQ8P_bkw"

let test_deterministic_vector_and_roundtrip () =
  let signed =
    Signed_url.sign ~app_key:(key ()) ~base_url:"https://example.test/"
      ~meth:Http.Method.GET ~path:"/storage/hero face.png"
      ~query:[ ("z", "last"); ("a", "2"); ("empty", ""); ("a", "1") ]
      ~expires:1_700_000_060L ()
  in
  Alcotest.(check string) "independent HKDF-HMAC vector" expected_vector signed;
  check_ok "absolute URL roundtrip"
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L signed);
  let reordered =
    "https://example.test/storage/hero%20face.png?signature="
    ^ signature_of signed ^ "&z=last&expires=1700000060&a=2&empty&a=1"
  in
  check_ok "sorted query accepts reordering and key-only empty value"
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L reordered);
  let origin_relative =
    Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET
      ~path:"/storage/hero face.png"
      ~query:[ ("z", "last"); ("a", "2"); ("empty", ""); ("a", "1") ]
      ~expires:1_700_000_060L ()
  in
  Alcotest.(check string)
    "origin-relative builder"
    (String.sub expected_vector
       (String.length "https://example.test")
       (String.length expected_vector - String.length "https://example.test"))
    origin_relative

let test_temporary_expiry_and_method_binding () =
  let signed =
    Signed_url.temporary ~app_key:(key ()) ~meth:Http.Method.GET
      ~path:"/media/private.png" ~now:1_700_000_000L ~ttl_s:60 ()
  in
  Alcotest.(check (option string))
    "temporary URL sets expires" (Some "1700000060")
    (Uri.get_query_param (Uri.of_string signed) "expires");
  check_ok "one second before expiry"
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_059L signed);
  check_error "exact expiry is rejected" `Expired
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_060L signed);
  check_error "wrong method fails signature" `Invalid_signature
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.POST
       ~now:1_700_000_000L signed);
  check_error "wrong app key fails signature" `Invalid_signature
    (Signed_url.verify ~app_key:(other_key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L signed)

let test_tampering_and_malformed_inputs () =
  let signed =
    Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET
      ~path:"/download/report.pdf"
      ~query:[ ("download", "yes") ]
      ~expires:1_700_000_060L ()
  in
  check_error "changed path" `Invalid_signature
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (Uri.with_path (Uri.of_string signed) "/download/other.pdf"
       |> Uri.to_string));
  check_error "changed query" `Invalid_signature
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (replace_query "download" "no" signed));
  check_error "changed expiry" `Invalid_signature
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (replace_query "expires" "1700000061" signed));
  check_error "added query" `Invalid_signature
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (add_query "admin" "true" signed));
  check_error "duplicate expires" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (add_query "expires" "1700000060" signed));
  check_error "duplicate signature" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (add_query "signature" (signature_of signed) signed));
  check_error "non-canonical expiry" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (replace_query "expires" "01700000060" signed));
  check_error "invalid signature encoding" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L
       (replace_query "signature" "not*base64url" signed));
  check_error "missing signature" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L "/download/report.pdf?expires=1700000060");
  check_error "fragment rejected" `Malformed
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L (signed ^ "#fragment"))

let test_percent_normalization_and_unicode () =
  let signed =
    Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET
      ~path:"/unicode/✓/a b.png"
      ~query:[ ("q", "a b"); ("reserved", "/;?&=+") ]
      ~expires:1_700_000_060L ()
  in
  check_ok "Unicode path and reserved query bytes roundtrip"
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L signed);
  let q_start = String.index signed '?' in
  let prefix = String.sub signed 0 q_start in
  let query =
    String.sub signed (q_start + 1) (String.length signed - q_start - 1)
  in
  let buf = Buffer.create (String.length query) in
  let rec copy i =
    if i >= String.length query then ()
    else if i + 3 <= String.length query && String.sub query i 3 = "%20" then (
      Buffer.add_char buf '+';
      copy (i + 3))
    else (
      Buffer.add_char buf query.[i];
      copy (i + 1))
  in
  copy 0;
  let plus_signed = prefix ^ "?" ^ Buffer.contents buf in
  check_ok "query plus and percent-space canonicalize equally"
    (Signed_url.verify ~app_key:(key ()) ~meth:Http.Method.GET
       ~now:1_700_000_000L plus_signed)

let test_request_handler_integration () =
  let app_key = key () in
  let signed =
    Signed_url.temporary ~app_key ~meth:Http.Method.GET ~path:"/media/local"
      ~query:[ ("key", "attachments/hero.png") ]
      ~now:1_700_000_000L ~ttl_s:300 ()
  in
  let handler req =
    match Signed_url.verify_request ~app_key ~now:1_700_000_100L req with
    | Ok () -> Http.Response.empty Http.Status.no_content
    | Error _ -> Http.Response.text Http.Status.forbidden "forbidden"
  in
  let valid = handler (Http.Request.make_test Http.Method.GET signed) in
  Alcotest.(check int)
    "WAI signed request accepted" 204
    (Http.Response.status valid);
  let invalid =
    handler
      (Http.Request.make_test Http.Method.GET (add_query "key" "other" signed))
  in
  Alcotest.(check int)
    "WAI tampered request rejected" 403
    (Http.Response.status invalid);
  let expired_req = Http.Request.make_test Http.Method.GET signed in
  let expired_handler =
    match
      Signed_url.verify_request ~app_key ~now:1_700_000_300L expired_req
    with
    | Ok () -> Http.Response.empty Http.Status.no_content
    | Error _ -> Http.Response.text Http.Status.forbidden "expired"
  in
  Alcotest.(check int)
    "WAI expired request rejected" 403
    (Http.Response.status expired_handler)

let test_configuration_validation () =
  let raises label fn =
    match fn () with
    | _ -> Alcotest.fail (label ^ ": expected Invalid_argument")
    | exception Invalid_argument _ -> ()
  in
  raises "negative expiry" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~expires:(-1L) ()
      |> ignore);
  raises "relative path" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"relative"
        ~expires:1L ()
      |> ignore);
  raises "network path" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"//evil/x"
        ~expires:1L ()
      |> ignore);
  raises "query in path" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x?a=1"
        ~expires:1L ()
      |> ignore);
  raises "reserved expires query" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~query:[ ("expires", "1") ]
        ~expires:1L ()
      |> ignore);
  raises "reserved signature query" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~query:[ ("signature", "forged") ]
        ~expires:1L ()
      |> ignore);
  raises "base URL path prefix" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~base_url:"https://example.test/app"
        ~meth:Http.Method.GET ~path:"/x" ~expires:1L ()
      |> ignore);
  raises "base URL userinfo" (fun () ->
      Signed_url.sign ~app_key:(key ())
        ~base_url:"https://user:pass@example.test" ~meth:Http.Method.GET
        ~path:"/x" ~expires:1L ()
      |> ignore);
  raises "base URL query" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~base_url:"https://example.test?x=1"
        ~meth:Http.Method.GET ~path:"/x" ~expires:1L ()
      |> ignore);
  raises "non-HTTP base URL" (fun () ->
      Signed_url.sign ~app_key:(key ()) ~base_url:"ftp://example.test"
        ~meth:Http.Method.GET ~path:"/x" ~expires:1L ()
      |> ignore);
  raises "zero TTL" (fun () ->
      Signed_url.temporary ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~now:1L ~ttl_s:0 ()
      |> ignore);
  raises "negative now" (fun () ->
      Signed_url.temporary ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~now:(-1L) ~ttl_s:1 ()
      |> ignore);
  raises "expiry overflow" (fun () ->
      Signed_url.temporary ~app_key:(key ()) ~meth:Http.Method.GET ~path:"/x"
        ~now:Int64.max_int ~ttl_s:1 ()
      |> ignore)

let () =
  Alcotest.run "test_signed_url"
    [
      ( "Signed_url",
        [
          Alcotest.test_case "deterministic vector and roundtrip" `Quick
            test_deterministic_vector_and_roundtrip;
          Alcotest.test_case "temporary expiry and method binding" `Quick
            test_temporary_expiry_and_method_binding;
          Alcotest.test_case "tampering and malformed inputs" `Quick
            test_tampering_and_malformed_inputs;
          Alcotest.test_case "percent normalization and Unicode" `Quick
            test_percent_normalization_and_unicode;
          Alcotest.test_case "direct-style request handler integration" `Quick
            test_request_handler_integration;
          Alcotest.test_case "configuration validation" `Quick
            test_configuration_validation;
        ] );
    ]
