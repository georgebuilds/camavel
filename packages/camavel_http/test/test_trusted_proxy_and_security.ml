(* MIT License. Unit and property tests for Trusted_proxy, Csrf, Security headers, HSTS, body caps, and leak guard. *)

module Http = Camavel_http
module Tp = Camavel_http.Trusted_proxy
module Sec = Camavel_http.Security
module Csrf = Camavel_http.Csrf
module Route = Camavel_shared.Route

let must_ok = function
  | Ok v -> v
  | Error errs ->
      let msg =
        String.concat "; "
          (List.map (Format.asprintf "%a" Tp.pp_parse_error) errs)
      in
      Alcotest.fail ("Unexpected parse error: " ^ msg)

(* ---- 1. Trusted_proxy_cidr ---- *)

let test_cidr_parsing_and_normalization () =
  Alcotest.(check bool) "none is_empty" true (Tp.is_empty Tp.none);
  Alcotest.(check (list string))
    "none canonical" []
    (Tp.to_canonical_strings Tp.none);
  Alcotest.(check (list string))
    "empty csv is none" []
    (Tp.to_canonical_strings (must_ok (Tp.parse_csv "   ")));

  let tp =
    must_ok
      (Tp.parse_csv
         "10.0.1.5/8, 192.168.1.10, 2001:db8:1::9/48, ::1, unix, \
          ::ffff:172.16.0.1/108")
  in
  Alcotest.(check bool) "non-empty" false (Tp.is_empty tp);
  Alcotest.(check (list string))
    "sorted canonical strings"
    [
      "10.0.0.0/8";
      "172.16.0.0/12";
      "192.168.1.10/32";
      "2001:db8:1::/48";
      "::1/128";
      "unix";
    ]
    (Tp.to_canonical_strings tp);

  (* Accumulates all invalid tokens in one pass *)
  (match Tp.parse_csv "10.0.0.0/8, not-an-ip, 10.0.0.0/99, , bad::/129" with
  | Ok _ -> Alcotest.fail "Expected parse_csv error on invalid tokens"
  | Error errs ->
      Alcotest.(check int) "accumulated 4 invalid entries" 4 (List.length errs));

  (* Peer address formats: bare v4, v4:port, bare v6, [v6]:port, mapped v6, tcp: prefix, unix *)
  let check_peer raw expected =
    match Tp.parse_peer_addr raw with
    | `Ip ip ->
        Alcotest.(check string) ("peer " ^ raw) expected (Ipaddr.to_string ip)
    | `Unix -> Alcotest.(check string) ("peer " ^ raw) expected "unix"
    | `Unknown -> Alcotest.(check string) ("peer " ^ raw) expected "unknown"
  in
  check_peer "203.0.113.50" "203.0.113.50";
  check_peer "203.0.113.50:51244" "203.0.113.50";
  check_peer "tcp:10.0.2.15:41900" "10.0.2.15";
  check_peer "2001:db8:1::9" "2001:db8:1::9";
  check_peer "[2001:db8:1::9]:38100" "2001:db8:1::9";
  check_peer "tcp:[::ffff:10.0.2.15]:41900" "10.0.2.15";
  check_peer "[::ffff:10.0.2.15]:41900" "10.0.2.15";
  check_peer "::ffff:192.168.1.10" "192.168.1.10";
  check_peer "unix:/tmp/camavel.sock" "unix";
  check_peer "unix" "unix";
  check_peer "invalid:addr:99999" "unknown";

  (* Dual-stack ::ffff:0:0/96 peer matches IPv4 CIDR *)
  Alcotest.(check bool)
    "mapped IPv6 peer trusted by IPv4 CIDR" true
    (Tp.is_trusted_peer tp "[::ffff:10.42.0.1]:54321");
  Alcotest.(check bool)
    "mapped IPv6 peer matches mapped V4 CIDR" true
    (Tp.is_trusted_peer tp "::ffff:172.20.5.9");
  Alcotest.(check bool)
    "unix socket trusted when configured" true
    (Tp.is_trusted_peer tp "unix:/run/caddy.sock");
  Alcotest.(check bool)
    "unix socket untrusted by default none" false
    (Tp.is_trusted_peer Tp.none "unix:/run/caddy.sock");
  Alcotest.(check bool)
    "loopback_only trusts 127.0.0.1, ::1, and unix" true
    (Tp.is_trusted_peer Tp.loopback_only "127.0.0.1:8080"
    && Tp.is_trusted_peer Tp.loopback_only "[::1]:8080"
    && Tp.is_trusted_peer Tp.loopback_only "unix:/tmp/dev.sock"
    && not (Tp.is_trusted_peer Tp.loopback_only "203.0.113.10:443"))

let test_qcheck_cidr_membership () =
  let gen_octet = QCheck2.Gen.int_range 0 255 in
  let gen_v4 =
    QCheck2.Gen.(
      let* a = gen_octet in
      let* b = gen_octet in
      let* c = gen_octet in
      let* d = gen_octet in
      return (Ipaddr.V4.make a b c d))
  in
  let gen_case =
    QCheck2.Gen.(
      let* ip = gen_v4 in
      let* bits = int_range 0 32 in
      let* probe = gen_v4 in
      return (ip, bits, probe))
  in
  let prop =
    QCheck2.Test.make ~count:500
      ~name:"IPv4, IPv6, and mapped-v6 CIDR membership" gen_case
      (fun (net_ip, bits, probe_v4) ->
        let prefix_str =
          Printf.sprintf "%s/%d" (Ipaddr.V4.to_string net_ip) bits
        in
        let v4_prefix = Ipaddr.V4.Prefix.of_string_exn prefix_str in
        let tp = must_ok (Tp.parse_csv prefix_str) in
        let expected = Ipaddr.V4.Prefix.mem probe_v4 v4_prefix in
        let actual_v4 = Tp.is_trusted_ip tp (Ipaddr.V4 probe_v4) in
        let mapped_v6 = Ipaddr.V6 (Ipaddr.v6_of_v4 probe_v4) in
        let actual_mapped = Tp.is_trusted_ip tp mapped_v6 in
        let normalized_ok =
          match Tp.normalize_ip mapped_v6 with
          | Ipaddr.V4 v4 -> Ipaddr.V4.compare v4 probe_v4 = 0
          | Ipaddr.V6 _ -> false
        in
        (* Also verify pure IPv6 /64 prefix matching *)
        let v6_net = Ipaddr.V6.make 0x2001 0x0db8 bits 0 0 0 0 0 in
        let v6_prefix_str =
          Printf.sprintf "%s/64" (Ipaddr.V6.to_string v6_net)
        in
        let tp_v6 = must_ok (Tp.parse_csv v6_prefix_str) in
        let v6_in = Ipaddr.V6.make 0x2001 0x0db8 bits 0 1 2 3 4 in
        let v6_out = Ipaddr.V6.make 0x2001 0x0db8 (bits + 1) 0 1 2 3 4 in
        actual_v4 = expected && actual_mapped = expected && normalized_ok
        && Tp.is_trusted_ip tp_v6 (Ipaddr.V6 v6_in)
        && not (Tp.is_trusted_ip tp_v6 (Ipaddr.V6 v6_out)))
  in
  QCheck2.Test.check_exn prop

(* ---- 2. Trusted_proxy_forwarding ---- *)

let test_forwarding_and_spoofing_defense () =
  let tp = must_ok (Tp.parse_csv "10.0.0.0/8, 2001:db8:1::/48") in

  (* 1. Untrusted peer cannot spoof X-Forwarded-For or X-Forwarded-Proto *)
  let req_untrusted =
    Http.Request.make ~meth:GET ~target:"/login"
      ~client_addr:"203.0.113.50:51244"
      ~headers:
        [
          ("X-Forwarded-For", "127.0.0.1");
          ("X-Forwarded-Proto", "https");
          ("X-Forwarded-Host", "evil.example");
        ]
      ()
  in
  let r1 = Tp.resolve tp req_untrusted in
  Alcotest.(check bool) "untrusted peer_trusted=false" false r1.peer_trusted;
  Alcotest.(check string)
    "untrusted client_ip is peer" "203.0.113.50" r1.client_ip;
  Alcotest.(check string)
    "untrusted scheme is http" "http"
    (Tp.scheme_to_string r1.scheme);
  Alcotest.(check (option string))
    "untrusted forwarded_host ignored" None r1.forwarded_host;

  (* 2. Trusted peer walks XFF right-to-left skipping internal proxy, ignoring attacker prefix *)
  let req_chain =
    Http.Request.make ~meth:POST ~target:"/login" ~client_addr:"10.0.2.15:41900"
      ~headers:
        [
          ("X-Forwarded-For", "1.2.3.4, 198.51.100.77, 10.0.1.9");
          ("X-Forwarded-Proto", "https");
          ("X-Forwarded-Host", "app.example.com");
        ]
      ()
  in
  let r2 = Tp.resolve tp req_chain in
  Alcotest.(check bool) "trusted peer_trusted=true" true r2.peer_trusted;
  Alcotest.(check string)
    "right-to-left selects real client" "198.51.100.77" r2.client_ip;
  Alcotest.(check string)
    "trusted scheme https" "https"
    (Tp.scheme_to_string r2.scheme);
  Alcotest.(check (option string))
    "trusted forwarded_host" (Some "app.example.com") r2.forwarded_host;

  (* 3. Multiple X-Forwarded-For headers in wire order *)
  let req_multi_xff =
    Http.Request.make ~meth:GET ~target:"/" ~client_addr:"10.0.2.15:41900"
      ~headers:
        [
          ("X-Forwarded-For", "1.1.1.1, 198.51.100.88");
          ("X-Forwarded-For", "10.0.9.9");
          ("X-Forwarded-Proto", "http");
          ("X-Forwarded-Proto", "https");
        ]
      ()
  in
  let r3 = Tp.resolve tp req_multi_xff in
  Alcotest.(check string)
    "multi-header XFF selects first untrusted from right" "198.51.100.88"
    r3.client_ip;
  Alcotest.(check string)
    "multi-header XFP rightmost wins" "https"
    (Tp.scheme_to_string r3.scheme);

  (* 4. Dual-stack ::ffff:10.0.2.15 peer with IPv6 client *)
  let req_mapped =
    Http.Request.make ~meth:GET ~target:"/"
      ~client_addr:"[::ffff:10.0.2.15]:41900"
      ~headers:
        [
          ("X-Forwarded-For", "2001:db8:9::42"); ("X-Forwarded-Proto", "https");
        ]
      ()
  in
  let r4 = Tp.resolve tp req_mapped in
  Alcotest.(check bool) "dual-stack peer trusted" true r4.peer_trusted;
  Alcotest.(check string) "extracted IPv6 client" "2001:db8:9::42" r4.client_ip;
  Alcotest.(check string)
    "dual-stack https" "https"
    (Tp.scheme_to_string r4.scheme);

  (* 5. Malformed XFF falls back safely to peer IP *)
  let req_garbage =
    Http.Request.make ~meth:GET ~target:"/" ~client_addr:"[2001:db8:1::9]:38100"
      ~headers:
        [
          ("X-Forwarded-For", "garbage-token");
          ("X-Forwarded-Proto", "http, https");
        ]
      ()
  in
  let r5 = Tp.resolve tp req_garbage in
  Alcotest.(check string)
    "garbage XFF falls back to peer" "2001:db8:1::9" r5.client_ip;
  Alcotest.(check string)
    "rightmost XFP https" "https"
    (Tp.scheme_to_string r5.scheme);

  (* 6. All internal hops returns leftmost valid internal IP *)
  let req_internal =
    Http.Request.make ~meth:GET ~target:"/" ~client_addr:"10.0.2.15:41900"
      ~headers:[ ("X-Forwarded-For", "10.0.0.5, 10.0.1.9") ]
      ()
  in
  let r6 = Tp.resolve tp req_internal in
  Alcotest.(check string)
    "all-trusted picks leftmost valid IP" "10.0.0.5" r6.client_ip;

  (* 7. Middleware attaches attr, updates client_addr, and is idempotent *)
  let observed = ref None in
  let h =
    Tp.middleware tp
      (Tp.middleware tp (fun req ->
           observed :=
             Some
               ( Tp.client_ip req,
                 Http.Request.client_addr req,
                 Tp.is_https req,
                 Option.map
                   (fun (r : Tp.resolved) ->
                     Option.map Ipaddr.to_string r.peer_ip)
                   (Http.Request.attr Tp.attr_key req) );
           Http.Response.empty Http.Status.ok))
  in
  ignore (h req_chain);
  match !observed with
  | Some (cip, raw_caddr, https, Some (Some peer)) ->
      Alcotest.(check string) "middleware client_ip" "198.51.100.77" cip;
      Alcotest.(check string)
        "middleware Request.client_addr" "198.51.100.77" raw_caddr;
      Alcotest.(check bool) "middleware is_https" true https;
      Alcotest.(check string) "middleware preserved peer_ip" "10.0.2.15" peer
  | _ -> Alcotest.fail "Expected resolved Trusted_proxy attr"

(* ---- 3. Csrf_defense_in_depth ---- *)

let test_csrf_defense_in_depth () =
  let allowed = [ "http://127.0.0.1:8000"; "https://app.example.com:443" ] in
  let session = Http.Session.Internal.fresh_at ~now_s:1_700_000_000.0 in
  let tok = Csrf.token_to_string (Csrf.token session) in

  (* Origin normalization *)
  Alcotest.(check (option string))
    "strip default https :443" (Some "https://app.example.com")
    (Csrf.normalize_origin "HTTPS://App.Example.COM:443");
  Alcotest.(check (option string))
    "strip default http :80" (Some "http://example.com")
    (Csrf.normalize_origin "http://example.com:80");
  Alcotest.(check (option string))
    "reject literal null" None
    (Csrf.normalize_origin "null");
  Alcotest.(check (option string))
    "reject path in Origin" None
    (Csrf.normalize_origin "https://app.example.com/posts");
  Alcotest.(check (option string))
    "reject userinfo in Origin" None
    (Csrf.normalize_origin "https://user:pass@app.example.com");

  (* Every state-changing method enforces CSRF *)
  let mutating_methods = [ Route.Method.POST; PUT; PATCH; DELETE; QUERY ] in
  List.iter
    (fun meth ->
      let mname = Route.Method.to_string meth in
      (* Cross-site fetch rejected immediately *)
      let r_cross =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:
            [
              ("Sec-Fetch-Site", "cross-site");
              ("Origin", "http://127.0.0.1:8000");
              (Csrf.header_name, tok);
            ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_cross with
      | Error `Cross_site_fetch ->
          let resp = Csrf.error_response r_cross `Cross_site_fetch in
          Alcotest.(check int)
            (mname ^ " cross-site 419")
            419
            (Http.Response.status resp)
      | _ -> Alcotest.fail (mname ^ ": expected Cross_site_fetch"));

      (* Origin: null rejected *)
      let r_null =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:[ ("Origin", "null"); (Csrf.header_name, tok) ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_null with
      | Error (`Origin_mismatch "null") -> ()
      | _ -> Alcotest.fail (mname ^ ": expected Origin_mismatch null"));

      (* Foreign Origin rejected *)
      let r_foreign =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:
            [ ("Origin", "https://evil.example"); (Csrf.header_name, tok) ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_foreign with
      | Error (`Origin_mismatch _) -> ()
      | _ -> Alcotest.fail (mname ^ ": expected foreign Origin_mismatch"));

      (* Sec-Fetch-Site: same-site without Origin/Referer rejected *)
      let r_samesite =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:[ ("Sec-Fetch-Site", "same-site"); (Csrf.header_name, tok) ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_samesite with
      | Error (`Origin_mismatch _) -> ()
      | _ -> Alcotest.fail (mname ^ ": expected same-site Origin_mismatch"));

      (* Missing token rejected *)
      let r_missing =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_missing with
      | Error `Missing_token -> ()
      | _ -> Alcotest.fail (mname ^ ": expected Missing_token"));

      (* Wrong token and oversize >256 token rejected *)
      let r_wrong =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:
            [
              ("Origin", "http://127.0.0.1:8000");
              (Csrf.header_name, "wrong-token");
            ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_wrong with
      | Error `Invalid_token -> ()
      | _ -> Alcotest.fail (mname ^ ": expected Invalid_token"));

      let r_huge =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:
            [
              ("Origin", "http://127.0.0.1:8000");
              (Csrf.header_name, String.make 300 'a');
            ]
          ()
      in
      (match Csrf.verify ~allowed_origins:allowed ~session r_huge with
      | Error `Invalid_token -> ()
      | _ -> Alcotest.fail (mname ^ ": expected Invalid_token on >256 bytes"));

      (* Valid origin + valid X-XSRF-Token accepted *)
      let r_ok =
        Http.Request.make ~meth ~target:"/api/posts/1"
          ~headers:
            [
              ("Sec-Fetch-Site", "same-origin");
              ("Origin", "https://app.example.com");
              (Csrf.xsrf_header_name, Uri.pct_encode tok);
            ]
          ()
      in
      Alcotest.(check bool)
        (mname ^ " valid CSRF accepted")
        true
        (Csrf.verify ~allowed_origins:allowed ~session r_ok = Ok ());

      (* Exempt_stateless bypasses CSRF *)
      Alcotest.(check bool)
        (mname ^ " Exempt_stateless allowed")
        true
        (Csrf.verify ~allowed_origins:allowed ~session
           ~policy:Csrf.Exempt_stateless r_missing
        = Ok ()))
    mutating_methods;

  (* Session-backed PATCH /api/posts/:id without CSRF returns 419 JSON with Cache-Control: no-store, private *)
  let api_route =
    Route.make ~name:"api.posts.update" ~group:Route.Group.Api
      ~meth:Route.Method.PATCH ~access:Route.Auth.Authenticated
      Route.Path.(s "api" / "posts" /: Route.Param.string ~name:"id")
  in
  let api_entries =
    [
      Http.Router.authenticated api_route (fun () _p _id _req ->
          Http.Response.json Http.Status.ok (`Assoc [ ("ok", `Bool true) ]));
    ]
  in
  let api_csrf_mw next req =
    let policy = Http.Router.csrf_policy_for_request api_entries req in
    match Csrf.verify ~allowed_origins:allowed ~session ~policy req with
    | Ok () -> next req
    | Error err -> Csrf.error_response req err
  in
  let principal : Http.Session.Principal.t =
    {
      user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string "u-1");
      email = "ada@example.com";
      email_verified_at = None;
    }
  in
  let api_handler =
    Http.Router.Api.dispatch ~env:() ~middleware:[ api_csrf_mw ]
      ~load_principal:(fun _ -> Some principal)
      api_entries
  in
  let r_no_csrf =
    api_handler
      (Http.Request.make ~meth:PATCH ~target:"/api/posts/p1"
         ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
         ())
  in
  Alcotest.(check int)
    "session API PATCH without CSRF -> 419" 419
    (Http.Response.status r_no_csrf);
  Alcotest.(check (option string))
    "419 Cache-Control" (Some "no-store, private")
    (Http.Response.header r_no_csrf "Cache-Control");
  let r_with_csrf =
    api_handler
      (Http.Request.make ~meth:PATCH ~target:"/api/posts/p1"
         ~headers:
           [ ("Origin", "http://127.0.0.1:8000"); (Csrf.header_name, tok) ]
         ())
  in
  Alcotest.(check int)
    "session API PATCH with CSRF -> 200" 200
    (Http.Response.status r_with_csrf)

(* ---- 4. Security_headers ---- *)

let test_security_headers () =
  let prod_policy = Sec.Headers_policy.default () in
  let expected_prod_csp =
    "default-src 'self'; base-uri 'self'; frame-ancestors 'none'; form-action \
     'self'; object-src 'none'; script-src 'self'; style-src 'self'; img-src \
     'self' data: blob:; font-src 'self'; connect-src 'self'"
  in
  Alcotest.(check string)
    "exact production CSP" expected_prod_csp prod_policy.content_security_policy;

  let cfg : Sec.config =
    {
      trusted_proxies = Tp.none;
      headers = prod_policy;
      default_max_body_bytes = 65_536;
      leak_guard = Sec.Response_leak_guard.disabled;
    }
  in
  let check_baseline label resp =
    Alcotest.(check (option string))
      (label ^ " CSP") (Some expected_prod_csp)
      (Http.Response.header resp "Content-Security-Policy");
    Alcotest.(check (option string))
      (label ^ " nosniff") (Some "nosniff")
      (Http.Response.header resp "X-Content-Type-Options");
    Alcotest.(check (option string))
      (label ^ " Referrer-Policy")
      (Some "strict-origin-when-cross-origin")
      (Http.Response.header resp "Referrer-Policy");
    Alcotest.(check (option string))
      (label ^ " X-Frame-Options")
      (Some "DENY")
      (Http.Response.header resp "X-Frame-Options")
  in

  (* HTML authenticated response *)
  let html_handler =
    Sec.middleware cfg (fun _req ->
        Http.Response.html Http.Status.ok
          "<!DOCTYPE html><script type=\"application/json\" \
           data-page=\"app\">{}</script>"
        |> Http.Response.add_set_cookie "camavel_session=abc; Path=/; HttpOnly")
  in
  let r_html =
    html_handler
      (Http.Request.make ~meth:GET ~target:"/posts"
         ~headers:[ ("Cookie", "camavel_session=abc") ]
         ())
  in
  check_baseline "HTML" r_html;
  Alcotest.(check (option string))
    "HTML authenticated Cache-Control" (Some "no-store, private")
    (Http.Response.header r_html "Cache-Control");

  (* Inertia XHR response *)
  let inertia_handler =
    Sec.middleware cfg (fun _req ->
        Http.Response.json Http.Status.ok
          (`Assoc [ ("component", `String "Posts/Index") ])
        |> Http.Response.with_header "X-Inertia" "true")
  in
  let r_inertia =
    inertia_handler
      (Http.Request.make ~meth:GET ~target:"/posts"
         ~headers:[ ("X-Inertia", "true"); ("Cookie", "camavel_session=abc") ]
         ())
  in
  check_baseline "Inertia" r_inertia;
  Alcotest.(check (option string))
    "Inertia authenticated Cache-Control" (Some "no-store, private")
    (Http.Response.header r_inertia "Cache-Control");

  (* API JSON response *)
  let api_handler =
    Sec.middleware cfg (fun _req ->
        Http.Response.json Http.Status.ok (`Assoc [ ("ok", `Bool true) ]))
  in
  let r_api =
    api_handler
      (Http.Request.make ~meth:GET ~target:"/api/posts/1"
         ~headers:
           [ ("Accept", "application/json"); ("Cookie", "camavel_session=abc") ]
         ())
  in
  check_baseline "API" r_api;
  Alcotest.(check (option string))
    "API authenticated Cache-Control" (Some "no-store, private")
    (Http.Response.header r_api "Cache-Control");

  (* Immutable /build/* asset preserves explicit Cache-Control *)
  let asset_handler =
    Sec.middleware cfg (fun _req ->
        Http.Response.text Http.Status.ok "console.log(1);"
        |> Http.Response.with_header "Cache-Control"
             "public, max-age=31536000, immutable")
  in
  let r_asset =
    asset_handler
      (Http.Request.make ~meth:GET ~target:"/build/assets/app-abc123.js"
         ~headers:[ ("Cookie", "camavel_session=abc") ]
         ())
  in
  check_baseline "Asset" r_asset;
  Alcotest.(check (option string))
    "Asset preserves immutable Cache-Control"
    (Some "public, max-age=31536000, immutable")
    (Http.Response.header r_asset "Cache-Control");

  (* Dev CSP appends Vite HTTP and WebSocket origins strictly when dev_vite_origin is set *)
  let dev_policy =
    Sec.Headers_policy.default ~dev_vite_origin:"http://127.0.0.1:5173"
      ~hsts_max_age_s:0 ()
  in
  let dev_csp = dev_policy.content_security_policy in
  Alcotest.(check bool)
    "dev CSP includes Vite HTTP origin" true
    (String.contains dev_csp ':'
    &&
    let needle = "http://127.0.0.1:5173" in
    let nlen = String.length needle in
    let rec has i =
      if i + nlen > String.length dev_csp then false
      else if String.sub dev_csp i nlen = needle then true
      else has (i + 1)
    in
    has 0);
  Alcotest.(check bool)
    "dev CSP includes Vite WS origin" true
    (let needle = "ws://127.0.0.1:5173" in
     let nlen = String.length needle in
     let rec has i =
       if i + nlen > String.length dev_csp then false
       else if String.sub dev_csp i nlen = needle then true
       else has (i + 1)
     in
     has 0);
  Alcotest.(check bool)
    "prod CSP has no unsafe-inline" false
    (let needle = "unsafe-inline" in
     let nlen = String.length needle in
     let rec has i =
       if i + nlen > String.length expected_prod_csp then false
       else if String.sub expected_prod_csp i nlen = needle then true
       else has (i + 1)
     in
     has 0)

(* ---- 5. Conditional_hsts ---- *)

let test_conditional_hsts () =
  let tp = must_ok (Tp.parse_csv "10.0.0.0/8") in
  let hsts_cfg : Sec.config =
    {
      trusted_proxies = tp;
      headers = Sec.Headers_policy.default ~hsts_max_age_s:31_536_000 ();
      default_max_body_bytes = 65_536;
      leak_guard = Sec.Response_leak_guard.disabled;
    }
  in
  let handler =
    Sec.middleware hsts_cfg (fun _req -> Http.Response.text Http.Status.ok "ok")
  in

  (* 1. Plain HTTP omits HSTS *)
  let r_http =
    handler
      (Http.Request.make ~meth:GET ~target:"/" ~client_addr:"10.0.1.5:40000"
         ~headers:[ ("X-Forwarded-Proto", "http") ]
         ())
  in
  Alcotest.(check (option string))
    "plain HTTP omits HSTS" None
    (Http.Response.header r_http "Strict-Transport-Security");

  (* 2. Untrusted peer spoofing X-Forwarded-Proto: https omits HSTS *)
  let r_spoof =
    handler
      (Http.Request.make ~meth:GET ~target:"/" ~client_addr:"203.0.113.9:40000"
         ~headers:[ ("X-Forwarded-Proto", "https") ]
         ())
  in
  Alcotest.(check (option string))
    "untrusted XFP https omits HSTS" None
    (Http.Response.header r_spoof "Strict-Transport-Security");

  (* 3. Trusted proxy with X-Forwarded-Proto: https emits exact HSTS *)
  let r_https =
    handler
      (Http.Request.make ~meth:GET ~target:"/" ~client_addr:"10.0.1.5:40000"
         ~headers:[ ("X-Forwarded-Proto", "https") ]
         ())
  in
  Alcotest.(check (option string))
    "trusted proxy HTTPS emits HSTS"
    (Some "max-age=31536000; includeSubDomains")
    (Http.Response.header r_https "Strict-Transport-Security");

  (* 4. force_https_assumed in production emits HSTS *)
  let forced_cfg =
    {
      hsts_cfg with
      headers =
        Sec.Headers_policy.default ~hsts_max_age_s:31_536_000
          ~force_https_assumed:true ();
    }
  in
  let r_forced =
    Sec.middleware forced_cfg
      (fun _req -> Http.Response.text Http.Status.ok "ok")
      (Http.Request.make ~meth:GET ~target:"/" ~client_addr:"203.0.113.9:40000"
         ())
  in
  Alcotest.(check (option string))
    "force_https_assumed emits HSTS"
    (Some "max-age=31536000; includeSubDomains")
    (Http.Response.header r_forced "Strict-Transport-Security")

(* ---- 6. Route_body_caps & Response_leak_guard ---- *)

module Counting_chunk_src = struct
  type t = { chunk_size : int; total_chunks : int; mutable emitted : int }

  let read_methods = []

  let single_read t dst =
    if t.emitted >= t.total_chunks then raise End_of_file
    else (
      t.emitted <- t.emitted + 1;
      let n = min t.chunk_size (Cstruct.length dst) in
      for i = 0 to n - 1 do
        Cstruct.set_char dst i 'x'
      done;
      n)
end

let counting_src_ops = Eio.Flow.Pi.source (module Counting_chunk_src)

let test_route_body_caps_and_leak_guard () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let small_route =
    Route.make ~name:"api.json.small" ~group:Route.Group.Api
      ~meth:Route.Method.POST ~access:Route.Auth.Public
      Route.Path.(s "api" / "json")
  in
  let upload_route =
    Route.make ~name:"api.upload.large" ~group:Route.Group.Api
      ~meth:Route.Method.POST ~access:Route.Auth.Public
      Route.Path.(s "api" / "upload")
  in
  let handler_called = ref false in
  let entries =
    [
      Http.Router.public ~max_body_bytes:65_536 small_route (fun () () req ->
          handler_called := true;
          let src = Http.Request.body_stream ~max_bytes:2_097_152 req in
          let buf = Cstruct.create 16_384 in
          let total = ref 0 in
          let rec drain () =
            match Eio.Flow.single_read src buf with
            | n ->
                total := !total + n;
                drain ()
            | exception End_of_file -> !total
          in
          let n = drain () in
          Http.Response.json Http.Status.ok (`Assoc [ ("bytes", `Int n) ]));
      Http.Router.public ~max_body_bytes:2_097_152 upload_route
        (fun () () req ->
          let src = Http.Request.body_stream ~max_bytes:2_097_152 req in
          let buf = Cstruct.create 16_384 in
          let total = ref 0 in
          let rec drain () =
            match Eio.Flow.single_read src buf with
            | n ->
                total := !total + n;
                drain ()
            | exception End_of_file -> !total
          in
          let n = drain () in
          Http.Response.json Http.Status.ok (`Assoc [ ("bytes", `Int n) ]));
    ]
  in
  let app =
    Http.Router.Api.dispatch ~env:() ~default_max_body_bytes:65_536
      ~load_principal:(fun _ -> None)
      entries
  in
  let one_mib = 1_048_576 in

  (* 1. Fixed Content-Length 1 MiB on 65_536 route rejected before reading body bytes *)
  handler_called := false;
  let fixed_src_state =
    { Counting_chunk_src.chunk_size = 16_384; total_chunks = 64; emitted = 0 }
  in
  let req_fixed_small =
    Http.Request.make_stream ~meth:POST ~raw_target:"/api/json"
      ~headers:
        (Http.Headers.of_list
           [
             ("Content-Length", string_of_int one_mib);
             ("Content-Type", "application/json");
           ])
      ~content_length:(Some (Int64.of_int one_mib))
      ~client_addr:"127.0.0.1" ~sw
      ~body_source:(fun () ->
        Eio.Resource.T (fixed_src_state, counting_src_ops))
  in
  let r_fixed_413 = app req_fixed_small in
  Alcotest.(check int)
    "fixed 1 MiB on 64 KiB route -> 413" 413
    (Http.Response.status r_fixed_413);
  Alcotest.(check (option string))
    "fixed 413 sets Connection: close" (Some "close")
    (Http.Response.header r_fixed_413 "Connection");
  Alcotest.(check bool)
    "fixed 413 rejected before handler invocation" false !handler_called;
  Alcotest.(check int) "fixed 413 read zero chunks" 0 fixed_src_state.emitted;

  (* 2. Chunked 1 MiB stream on 65_536 route aborts on threshold chunk (chunk #5 of 16 KiB) *)
  let chunked_src_state =
    { Counting_chunk_src.chunk_size = 16_384; total_chunks = 64; emitted = 0 }
  in
  let req_chunked_small =
    Http.Request.make_stream ~meth:POST ~raw_target:"/api/json"
      ~headers:
        (Http.Headers.of_list
           [
             ("Transfer-Encoding", "chunked");
             ("Content-Type", "application/json");
           ])
      ~content_length:None ~client_addr:"127.0.0.1" ~sw
      ~body_source:(fun () ->
        Eio.Resource.T (chunked_src_state, counting_src_ops))
  in
  let r_chunked_413 = app req_chunked_small in
  Alcotest.(check int)
    "chunked 1 MiB on 64 KiB route -> 413" 413
    (Http.Response.status r_chunked_413);
  Alcotest.(check (option string))
    "chunked 413 sets Connection: close" (Some "close")
    (Http.Response.header r_chunked_413 "Connection");
  Alcotest.(check bool)
    "chunked 413 aborted early at threshold chunk (5 of 64)" true
    (chunked_src_state.emitted = 5);
  let j_413 =
    Yojson.Safe.from_string (Http.Response.body_string r_chunked_413)
  in
  Alcotest.(check string)
    "413 JSON error slug" "payload_too_large"
    Yojson.Safe.Util.(member "error" j_413 |> to_string);
  Alcotest.(check int)
    "413 JSON maxBytes" 65_536
    Yojson.Safe.Util.(member "maxBytes" j_413 |> to_int);

  (* 3. Explicit 2 MiB route accepts the exact same 1 MiB chunked stream *)
  let upload_src_state =
    { Counting_chunk_src.chunk_size = 16_384; total_chunks = 64; emitted = 0 }
  in
  let req_chunked_large =
    Http.Request.make_stream ~meth:POST ~raw_target:"/api/upload"
      ~headers:
        (Http.Headers.of_list
           [
             ("Transfer-Encoding", "chunked");
             ("Content-Type", "application/octet-stream");
           ])
      ~content_length:None ~client_addr:"127.0.0.1" ~sw
      ~body_source:(fun () ->
        Eio.Resource.T (upload_src_state, counting_src_ops))
  in
  let r_large_200 = app req_chunked_large in
  Alcotest.(check int)
    "1 MiB chunked on 2 MiB route -> 200" 200
    (Http.Response.status r_large_200);
  Alcotest.(check int)
    "2 MiB route read all 64 chunks" 64 upload_src_state.emitted;
  let j_200 = Yojson.Safe.from_string (Http.Response.body_string r_large_200) in
  Alcotest.(check int)
    "2 MiB route byte count" one_mib
    Yojson.Safe.Util.(member "bytes" j_200 |> to_int);

  (* 4. Response_leak_guard traps leaked secret in body/headers but ignores Set-Cookie *)
  let guard =
    Sec.Response_leak_guard.create
      ~sensitive_literals:[ ("app_key:raw", "SUPER_SECRET_APP_KEY_1234567890") ]
      ()
  in
  let safe_resp =
    Http.Response.text Http.Status.ok "hello world"
    |> Http.Response.add_set_cookie
         "camavel_session=SUPER_SECRET_APP_KEY_1234567890; Path=/"
  in
  Sec.Response_leak_guard.inspect_exn guard safe_resp;
  let leaked_resp =
    Http.Response.text Http.Status.ok "debug: SUPER_SECRET_APP_KEY_1234567890"
  in
  let trapped =
    try
      Sec.Response_leak_guard.inspect_exn guard leaked_resp;
      false
    with Sec.Response_leak_guard.Secret_leak_detected { marker } ->
      String.equal marker "app_key:raw"
  in
  Alcotest.(check bool) "Response_leak_guard trapped leaked secret" true trapped

let test_headers_crlf_and_request_body_cache () =
  let assert_invalid label f =
    match f () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.fail ("Expected Invalid_argument for " ^ label)
  in
  assert_invalid "CRLF in Headers.set value" (fun () ->
      ignore
        (Http.Headers.set Http.Headers.empty "Location"
           "/ok\r\nSet-Cookie: evil=1"));
  assert_invalid "LF in Response.redirect" (fun () ->
      ignore (Http.Response.redirect "/next\nX-Injected: 1"));
  assert_invalid "NUL in Headers.add value" (fun () ->
      ignore (Http.Headers.add Http.Headers.empty "X-Test" "a\x00b"));
  assert_invalid "space in header name" (fun () ->
      ignore (Http.Headers.set Http.Headers.empty "Bad Name" "x"));
  assert_invalid "empty header name" (fun () ->
      ignore (Http.Headers.of_list [ ("", "x") ]));
  let valid_hdrs =
    Http.Headers.of_list
      [ ("HX-Trigger", "{\"saved\": true}"); ("X-Tab", "a\tb") ]
  in
  Alcotest.(check (option string))
    "valid header value preserved" (Some "{\"saved\": true}")
    (Http.Headers.get valid_hdrs "HX-Trigger");

  (* Request.read_body caches streaming body and enforces tighter inner caps *)
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let consumed = ref false in
  let one_shot_source () =
    if !consumed then
      (Eio.Flow.string_source "" :> Eio.Flow.source_ty Eio.Resource.t)
    else (
      consumed := true;
      (Eio.Flow.string_source "hello=world&count=42"
        :> Eio.Flow.source_ty Eio.Resource.t))
  in
  let req =
    Http.Request.make_stream ~meth:POST ~raw_target:"/submit"
      ~headers:Http.Headers.empty ~content_length:None ~client_addr:"127.0.0.1"
      ~sw ~body_source:one_shot_source
  in
  Alcotest.(check bool)
    "first streaming read_body succeeds" true
    (Http.Request.read_body ~max_bytes:1024 req = Ok "hello=world&count=42");
  let req_with_method = Http.Request.with_method PATCH req in
  Alcotest.(check bool)
    "second read_body returns cached payload" true
    (Http.Request.read_body ~max_bytes:1024 req_with_method
    = Ok "hello=world&count=42");
  let req_tight = Http.Request.with_max_body_bytes 5 req_with_method in
  Alcotest.(check bool)
    "tighter inner cap rejects cached payload" true
    (match Http.Request.read_body ~max_bytes:1024 req_tight with
    | Error (`Payload_too_large 20) -> true
    | _ -> false);
  let req_no_cl =
    Http.Request.make ~meth:POST ~target:"/x" ~body:"0123456789" ()
    |> Http.Request.with_max_body_bytes 4
  in
  let raised_413 =
    try
      ignore (Http.Request.body req_no_cl);
      false
    with
    | Http.Request.Payload_too_large { max_bytes = 4; observed_bytes = 10 } ->
      true
  in
  Alcotest.(check bool)
    "Request.body enforces max_body_bytes on buffered Request.make" true
    raised_413;

  (* Canonical Request.prefers_json + Deadline 408 JSON on /api/* with Accept: */* *)
  let api_req_star =
    Http.Request.make ~meth:GET ~target:"/api/slow"
      ~headers:[ ("Accept", "*/*") ]
      ()
  in
  Alcotest.(check bool)
    "Request.prefers_json true for /api/* with Accept: */*" true
    (Http.Request.prefers_json api_req_star);
  let r_413_api = Http.Response.content_too_large_for_request api_req_star in
  Alcotest.(check int) "413 status" 413 (Http.Response.status r_413_api);
  Alcotest.(check (option string))
    "413 on /api/* is application/json" (Some "application/json; charset=utf-8")
    (Http.Response.header r_413_api "Content-Type");
  Eio_main.run @@ fun stdenv ->
  let slow_handler =
    Http.Deadline.with_deadline ~clock:stdenv#clock ~timeout_s:0.01 (fun _req ->
        Eio.Time.sleep stdenv#clock 0.5;
        Http.Response.text Http.Status.ok "late")
  in
  let r_408_api = slow_handler api_req_star in
  Alcotest.(check int) "408 status" 408 (Http.Response.status r_408_api);
  Alcotest.(check (option string))
    "Deadline 408 on /api/slow with Accept: */* is application/json"
    (Some "application/json; charset=utf-8")
    (Http.Response.header r_408_api "Content-Type")

let test_direct_tls_is_secure_hsts_and_cookies () =
  let plain_req = Http.Request.make ~meth:GET ~target:"/app" () in
  Alcotest.(check bool)
    "plain request is_secure=false" false
    (Http.Request.is_secure plain_req);
  Alcotest.(check bool)
    "plain request not https" false
    (Http.Trusted_proxy.is_https plain_req);

  let tls_req =
    Http.Request.make ~is_secure:true ~client_addr:"198.51.100.42:54321"
      ~meth:GET ~target:"/app" ()
  in
  Alcotest.(check bool)
    "direct TLS request is_secure=true" true
    (Http.Request.is_secure tls_req);
  let resolved = Http.Trusted_proxy.resolve Http.Trusted_proxy.none tls_req in
  Alcotest.(check bool)
    "peer_trusted=false with Trusted_proxy.none" false resolved.peer_trusted;
  Alcotest.(check string)
    "direct TLS scheme is https" "https"
    (Http.Trusted_proxy.scheme_to_string resolved.scheme);
  Alcotest.(check bool)
    "Trusted_proxy.is_https true without middleware" true
    (Http.Trusted_proxy.is_https tls_req);

  (* Security middleware emits HSTS with Trusted_proxy.none and force_https_assumed=false *)
  let sec_cfg =
    {
      Sec.trusted_proxies = Http.Trusted_proxy.none;
      headers = Sec.Headers_policy.default ~force_https_assumed:false ();
      default_max_body_bytes = 1_048_576;
      leak_guard = Sec.Response_leak_guard.disabled;
    }
  in
  let handler =
    Sec.middleware sec_cfg (fun _req -> Http.Response.text Http.Status.ok "ok")
  in
  let tls_resp = handler tls_req in
  Alcotest.(check (option string))
    "HSTS emitted on direct TLS without proxy headers"
    (Some "max-age=31536000; includeSubDomains")
    (Http.Response.header tls_resp "Strict-Transport-Security");
  let plain_resp = handler plain_req in
  Alcotest.(check (option string))
    "HSTS omitted on plain HTTP" None
    (Http.Response.header plain_resp "Strict-Transport-Security");

  (* Session_store middleware emits Secure cookies automatically when is_secure=true *)
  Eio_main.run @@ fun stdenv ->
  let store = Http.Session.Store.in_memory () in
  let sess_handler =
    Http.Session_store.Middleware.wrap ~store ~clock:stdenv#clock
      ~secure_cookies:false (fun req ->
        let sess = Http.Session_store.Middleware.require_session req in
        Http.Session.put sess ~key:"hello" "world";
        Http.Response.text Http.Status.ok "ok")
  in
  let sess_resp = sess_handler tls_req in
  let cookies =
    Http.Headers.get_all (Http.Response.headers sess_resp) "Set-Cookie"
  in
  Alcotest.(check bool) "emits at least one Set-Cookie" true (cookies <> []);
  let has_secure s =
    let needle = "; Secure" in
    let nlen = String.length needle in
    let slen = String.length s in
    let rec loop i =
      if i + nlen > slen then false
      else if String.sub s i nlen = needle then true
      else loop (i + 1)
    in
    loop 0
  in
  List.iter
    (fun c ->
      Alcotest.(check bool)
        ("Set-Cookie has Secure flag: " ^ c)
        true (has_secure c))
    cookies

let test_head_falls_back_to_get () =
  let module Route = Camavel_shared.Route in
  let route meth path name =
    Route.make ~name ~group:Route.Group.Web ~access:Route.Auth.Public ~meth
      (Route.Path.s path)
  in
  let public r body =
    Http.Router.public r (fun () () _ -> Http.Response.text Http.Status.ok body)
  in
  let handler =
    Http.Router.dispatch ~env:()
      ~load_principal:(fun _ -> None)
      ~on_unauthenticated:(fun _ _ ->
        Http.Response.empty Http.Status.unauthorized)
      ~on_unverified:(fun _ _ -> Http.Response.empty Http.Status.forbidden)
      [
        public (route Route.Method.GET "page" "page") "get";
        public (route Route.Method.GET "both" "both.get") "get";
        public (route Route.Method.HEAD "both" "both.head") "head";
        public (route Route.Method.POST "form" "form") "post";
        Http.Router.mount ~prefix:"/" (fun _ ->
            Http.Response.text Http.Status.not_found "mount");
      ]
  in
  let send meth target = handler (Http.Request.make ~meth ~target ()) in
  let check name (status, body) resp =
    Alcotest.(check int) name status (Http.Response.status resp);
    match resp.Http.Response.body with
    | Http.Body.String b -> Alcotest.(check string) name body b
    | _ -> Alcotest.fail name
  in
  check "HEAD uses the GET route" (200, "get") (send HEAD "/page");
  check "an explicit HEAD route wins" (200, "head") (send HEAD "/both");
  check "other paths still reach the mount" (404, "mount") (send HEAD "/none");
  let no_mount =
    Http.Router.dispatch ~env:()
      ~load_principal:(fun _ -> None)
      ~on_unauthenticated:(fun _ _ ->
        Http.Response.empty Http.Status.unauthorized)
      ~on_unverified:(fun _ _ -> Http.Response.empty Http.Status.forbidden)
      [
        public (route Route.Method.GET "page" "page") "get";
        public (route Route.Method.POST "form" "form") "post";
      ]
  in
  let allow meth target =
    let r = no_mount (Http.Request.make ~meth ~target ()) in
    (Http.Response.status r, Http.Response.header r "Allow")
  in
  Alcotest.(check (pair int (option string)))
    "Allow lists HEAD with GET" (405, Some "GET, HEAD") (allow POST "/page");
  Alcotest.(check (pair int (option string)))
    "HEAD on a POST route" (405, Some "POST") (allow HEAD "/form")

let () =
  Alcotest.run "test_trusted_proxy_and_security"
    [
      ( "Trusted_proxy_cidr",
        [
          Alcotest.test_case "HEAD falls back to the GET route" `Quick
            test_head_falls_back_to_get;
          Alcotest.test_case "CIDR parsing, normalization, dual-stack peers"
            `Quick test_cidr_parsing_and_normalization;
          Alcotest.test_case "QCheck2 500 IPv4/IPv6/mapped-v6 CIDR cases" `Quick
            test_qcheck_cidr_membership;
        ] );
      ( "Trusted_proxy_forwarding",
        [
          Alcotest.test_case
            "untrusted peer spoofing defense & right-to-left XFF hop walk"
            `Quick test_forwarding_and_spoofing_defense;
          Alcotest.test_case
            "direct TLS Request.is_secure activates HSTS and Secure cookies"
            `Quick test_direct_tls_is_secure_hsts_and_cookies;
        ] );
      ( "Csrf_defense_in_depth",
        [
          Alcotest.test_case
            "Sec-Fetch-Site, Origin/null, SHA-256 Eqaf, mutating methods, and \
             session API CSRF"
            `Quick test_csrf_defense_in_depth;
        ] );
      ( "Security_headers",
        [
          Alcotest.test_case
            "CSP, nosniff, Referrer-Policy, X-Frame-Options, authenticated \
             Cache-Control, immutable /build/*"
            `Quick test_security_headers;
        ] );
      ( "Conditional_hsts",
        [
          Alcotest.test_case
            "HSTS emitted only on trusted HTTPS or production force_https"
            `Quick test_conditional_hsts;
        ] );
      ( "Route_body_caps",
        [
          Alcotest.test_case
            "early 413 on fixed/chunked 64 KiB route, 2 MiB override, and \
             Response_leak_guard"
            `Quick test_route_body_caps_and_leak_guard;
          Alcotest.test_case
            "Headers CRLF/NUL/tchar validation and Request.read_body caching"
            `Quick test_headers_crlf_and_request_body_cache;
        ] );
    ]
