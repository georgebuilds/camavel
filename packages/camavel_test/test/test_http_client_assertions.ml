(* MIT License. Unit tests for Camavel_test.Http_client_assertions. *)

module Http = Camavel_http
module Assertions = Camavel_test.Http_client_assertions

let test_http_client_assertions () =
  let stripe_key =
    Result.get_ok (Camavel.Secret.of_nonempty_token "sk_test_assertions_9988")
  in
  let fake =
    Assertions.Fake.make ~base_url:"https://api.stripe.com/v1"
      ~bearer_token:stripe_key ()
  in
  Assertions.assert_nothing_sent fake;
  Assertions.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_prefix:"https://api.stripe.com/v1/checkout/sessions"
    (`Assoc [ ("id", `String "cs_live_1") ]);
  Assertions.Fake.stub_json fake ~meth:Http.Method.POST
    ~url_exact:"https://api.openai.com/v1/images/generations"
    (`Assoc [ ("created", `Int 1) ]);

  let client = Assertions.Fake.client fake in
  ignore
    (Result.get_ok
       (Http.Client.post_form client "/checkout/sessions"
          [ ("mode", "payment"); ("currency", "usd") ]));
  ignore
    (Result.get_ok
       (Http.Client.post_json client
          ~headers:[ ("X-Trace", "tr_1") ]
          "https://api.openai.com/v1/images/generations"
          (`Assoc [ ("model", `String "gpt-image-1-mini") ])));

  Assertions.assert_sent_count 2 fake;
  let stripe_req =
    Assertions.assert_sent ~meth:Http.Method.POST
      ~url_exact:"https://api.stripe.com/v1/checkout/sessions" fake
  in
  Assertions.assert_bearer_token stripe_key stripe_req;
  Assertions.assert_form_field ~name:"mode" ~expected:"payment" stripe_req;
  Assertions.assert_form_field ~name:"currency" ~expected:"usd" stripe_req;

  let openai_req =
    Assertions.assert_sent ~meth:Http.Method.POST
      ~url_prefix:"https://api.openai.com/" ~header:("X-Trace", "tr_1")
      ~body_contains:"gpt-image-1-mini" fake
  in
  Assertions.assert_header "X-Trace" "tr_1" openai_req;
  let body_json = Assertions.assert_json_body openai_req in
  Alcotest.(check string)
    "parsed model" "gpt-image-1-mini"
    Yojson.Safe.Util.(body_json |> member "model" |> to_string);

  Assertions.assert_not_sent ~meth:Http.Method.DELETE fake;

  (* Wrong bearer token fails without leaking secret *)
  let wrong_key =
    Result.get_ok (Camavel.Secret.of_nonempty_token "sk_test_wrong_0000")
  in
  let failed_cleanly =
    try
      Assertions.assert_bearer_token wrong_key stripe_req;
      false
    with exn ->
      let msg = Printexc.to_string exn in
      not
        (String.contains msg '9'
        && String.length msg > 0
        &&
        let sub = "sk_test_assertions_9988" in
        let sl = String.length sub in
        let rec has i =
          if i + sl > String.length msg then false
          else if String.sub msg i sl = sub then true
          else has (i + 1)
        in
        has 0)
  in
  Alcotest.(check bool)
    "wrong bearer fails without leaking secret" true failed_cleanly

let () =
  Alcotest.run "camavel_test.http_client_assertions"
    [
      ( "assertions",
        [
          Alcotest.test_case "Fake stubbing and Alcotest request assertions"
            `Quick test_http_client_assertions;
        ] );
    ]
