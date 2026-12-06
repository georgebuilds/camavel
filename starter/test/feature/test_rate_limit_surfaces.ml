module Http = Camavel_http
module Rate_limit = Http.Rate_limit
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let header_opt (resp : Client.test_response) name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    resp.headers

let assert_common_429_headers ~label (resp : Client.test_response) =
  Client.assert_status 429 resp;
  let retry_after =
    match header_opt resp "Retry-After" with
    | Some s -> (
        match int_of_string_opt (String.trim s) with
        | Some n -> n
        | None -> Alcotest.failf "%s: non-integer Retry-After %S" label s)
    | None -> Alcotest.failf "%s: missing Retry-After header" label
  in
  Alcotest.(check bool) (label ^ " Retry-After >= 1") true (retry_after >= 1);
  Alcotest.(check (option string))
    (label ^ " X-RateLimit-Limit=1")
    (Some "1")
    (header_opt resp "X-RateLimit-Limit");
  Alcotest.(check (option string))
    (label ^ " X-RateLimit-Remaining=0")
    (Some "0")
    (header_opt resp "X-RateLimit-Remaining");
  Alcotest.(check bool)
    (label ^ " X-RateLimit-Reset present")
    true
    (Option.is_some (header_opt resp "X-RateLimit-Reset"));
  Alcotest.(check (option string))
    (label ^ " Cache-Control: no-store, private")
    (Some "no-store, private")
    (header_opt resp "Cache-Control");
  let vary = Option.value ~default:"" (header_opt resp "Vary") in
  Alcotest.(check bool)
    (label ^ " Vary has Accept")
    true
    (contains_sub vary "Accept");
  Alcotest.(check bool)
    (label ^ " Vary has X-Inertia")
    true
    (contains_sub vary "X-Inertia")

let assert_json_429_body ~label ~expected_limiter (resp : Client.test_response)
    =
  let j = Yojson.Safe.from_string resp.body in
  let open Yojson.Safe.Util in
  Alcotest.(check int)
    (label ^ " schemaVersion=1")
    1
    (member "schemaVersion" j |> to_int);
  Alcotest.(check string)
    (label ^ " error=too_many_requests")
    "too_many_requests"
    (member "error" j |> to_string);
  Alcotest.(check string)
    (label ^ " limiter") expected_limiter
    (member "limiter" j |> to_string);
  Alcotest.(check int) (label ^ " limit=1") 1 (member "limit" j |> to_int);
  Alcotest.(check int)
    (label ^ " remaining=0") 0
    (member "remaining" j |> to_int);
  Alcotest.(check bool)
    (label ^ " retryAfterSeconds >= 1")
    true
    (member "retryAfterSeconds" j |> to_int >= 1);
  Alcotest.(check bool)
    (label ^ " resetAt present")
    true
    (match member "resetAt" j with `Int _ | `Intlit _ -> true | _ -> false)

let run_surfaces _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_400_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~rate_limit_driver:Camavel.Config.Rate_limit_sql
      ~session_driver:Http.Session_store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  let fake_mail = Camavel.Mail.Fake.make ~clock () in
  let env =
    Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
      ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
      ~executor_pool ~db:pool ~sessions
      ~mail:(Camavel.Mail.Fake.service fake_mail)
      ()
  in
  let web_rule =
    Rate_limit.Rule.fixed_window ~name:"surface.web" ~limit:1 ~window_s:60
      ~key_by:(Rate_limit.Key_by.ip ()) ()
  in
  let api_rule =
    Rate_limit.Rule.fixed_window ~name:"surface.api" ~limit:1 ~window_s:60
      ~key_by:(Rate_limit.Key_by.ip ()) ()
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost
      ~web_rate_limits:[ web_rule ] ~api_rate_limits:[ api_rule ] env
  in
  let client = Client.make ~sw handler in

  (* 1. /api/* surface: 1st request passes through, 2nd returns 429 schemaVersion: 1 JSON *)
  let api1 =
    Client.get client "/api/posts/01950000-0000-7000-8000-000000000001"
  in
  Client.assert_status 401 api1;
  Alcotest.(check (option string))
    "/api/* allowed carries X-RateLimit-Remaining=0" (Some "0")
    (header_opt api1 "X-RateLimit-Remaining");
  let api2 =
    Client.get client "/api/posts/01950000-0000-7000-8000-000000000001"
  in
  assert_common_429_headers ~label:"api" api2;
  assert_json_429_body ~label:"api" ~expected_limiter:"surface.api" api2;

  (* 2. Web surfaces: consume the single allowed web request first *)
  let web1 = Client.get client "/login" in
  Client.assert_status 200 web1;
  Alcotest.(check (option string))
    "web allowed carries X-RateLimit-Limit=1" (Some "1")
    (header_opt web1 "X-RateLimit-Limit");

  (* 2a. Browser HTML5 429 *)
  let web_html = Client.get client "/login" in
  assert_common_429_headers ~label:"browser_html" web_html;
  Alcotest.(check bool)
    "browser HTML5 starts with <!DOCTYPE html>" true
    (contains_sub web_html.body "<!DOCTYPE html>");
  Alcotest.(check bool)
    "browser HTML5 shows 429 heading" true
    (contains_sub web_html.body "429 Too Many Requests");

  (* 2b. HTMX HX-Request: true returns inline .cm-flash-error fragment without <!DOCTYPE html> *)
  let web_htmx =
    Client.get client ~headers:[ ("HX-Request", "true") ] "/html/login"
  in
  assert_common_429_headers ~label:"htmx_fragment" web_htmx;
  Alcotest.(check bool)
    "HTMX fragment contains .cm-flash-error" true
    (contains_sub web_htmx.body "cm-flash-error");
  Alcotest.(check bool)
    "HTMX fragment omits <!DOCTYPE html>" false
    (contains_sub web_htmx.body "<!DOCTYPE html>");

  (* 2c. Accept: application/json on web route returns schemaVersion: 1 JSON *)
  let web_accept_json =
    Client.get client ~headers:[ ("Accept", "application/json") ] "/login"
  in
  assert_common_429_headers ~label:"accept_json" web_accept_json;
  assert_json_429_body ~label:"accept_json" ~expected_limiter:"surface.web"
    web_accept_json;

  (* 2d. X-Inertia: true returns schemaVersion: 1 JSON *)
  let web_inertia =
    Client.get client ~headers:[ ("X-Inertia", "true") ] "/login"
  in
  assert_common_429_headers ~label:"inertia_xhr" web_inertia;
  assert_json_429_body ~label:"inertia_xhr" ~expected_limiter:"surface.web"
    web_inertia;

  (* 3. /healthz is never throttled even while web bucket is exhausted *)
  let health = Client.get client "/healthz" in
  Client.assert_status 200 health

let () =
  Alcotest.run "test_rate_limit_surfaces"
    [
      ( "Rate_limit_429_content_negotiation",
        Camavel_test.Db_harness.dual_dialect_cases
          ~migrations_dir:(migrations_dir ())
          "JSON (/api/*, Accept, X-Inertia), browser HTML5, HTMX fragment, \
           Retry-After, Cache-Control, Vary, and /healthz exemption"
          run_surfaces );
    ]
