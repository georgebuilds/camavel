(* MIT License. In-process Eio OAuth2/OIDC mock provider server for offline tests. *)

open Camavel_driver_oauth

let b64url s =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet s

let big_endian_bytes_of_z z =
  let raw_le = Z.to_bits z in
  let len = String.length raw_le in
  let rec trim_len n =
    if n > 0 && raw_le.[n - 1] = '\x00' then trim_len (n - 1) else n
  in
  let actual = trim_len len in
  if actual = 0 then "\x00"
  else
    let out = Bytes.create actual in
    for i = 0 to actual - 1 do
      Bytes.set out i raw_le.[actual - 1 - i]
    done;
    Bytes.unsafe_to_string out

type key_bundle = {
  rsa_kid : string;
  rsa_priv : Mirage_crypto_pk.Rsa.priv;
  pss_kid : string;
  pss_priv : Mirage_crypto_pk.Rsa.priv;
  ec_kid : string;
  ec_priv : Mirage_crypto_ec.P256.Dsa.priv;
  ec_pub : Mirage_crypto_ec.P256.Dsa.pub;
  p384_kid : string;
  p384_priv : Mirage_crypto_ec.P384.Dsa.priv;
  p384_pub : Mirage_crypto_ec.P384.Dsa.pub;
  ed_kid : string;
  ed_priv : Mirage_crypto_ec.Ed25519.priv;
  ed_pub : Mirage_crypto_ec.Ed25519.pub;
}

let rng_init = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_init false true then
    Mirage_crypto_rng_unix.use_default ()

let generate_keys ?(suffix = "v1") () =
  ensure_rng ();
  let rsa_priv = Mirage_crypto_pk.Rsa.generate ~bits:2048 () in
  let pss_priv = Mirage_crypto_pk.Rsa.generate ~bits:2048 () in
  let ec_priv, ec_pub = Mirage_crypto_ec.P256.Dsa.generate () in
  let p384_priv, p384_pub = Mirage_crypto_ec.P384.Dsa.generate () in
  let ed_priv, ed_pub = Mirage_crypto_ec.Ed25519.generate () in
  {
    rsa_kid = "rsa-" ^ suffix;
    rsa_priv;
    pss_kid = "pss-" ^ suffix;
    pss_priv;
    ec_kid = "ec-" ^ suffix;
    ec_priv;
    ec_pub;
    p384_kid = "p384-" ^ suffix;
    p384_priv;
    p384_pub;
    ed_kid = "ed-" ^ suffix;
    ed_priv;
    ed_pub;
  }

let p384_jwk ?(alg = Some "ES384") ?(crv = "P-384") ~kid pub =
  let octets = Mirage_crypto_ec.P384.Dsa.pub_to_octets ~compress:false pub in
  `Assoc
    ([
       ("kty", `String "EC");
       ("crv", `String crv);
       ("use", `String "sig");
       ("kid", `String kid);
       ("x", `String (b64url (String.sub octets 1 48)));
       ("y", `String (b64url (String.sub octets 49 48)));
     ]
    @ match alg with Some a -> [ ("alg", `String a) ] | None -> [])

let rsa_jwk ?alg ~kid (pub : Mirage_crypto_pk.Rsa.pub) =
  `Assoc
    ([
       ("kty", `String "RSA");
       ("use", `String "sig");
       ("kid", `String kid);
       ("n", `String (b64url (big_endian_bytes_of_z pub.n)));
       ("e", `String (b64url (big_endian_bytes_of_z pub.e)));
     ]
    @ match alg with Some a -> [ ("alg", `String a) ] | None -> [])

let jwks_of_bundle kb =
  let ec_octets =
    Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:false kb.ec_pub
  in
  let ec_x = String.sub ec_octets 1 32 in
  let ec_y = String.sub ec_octets 33 32 in
  let ec_jwk =
    `Assoc
      [
        ("kty", `String "EC");
        ("crv", `String "P-256");
        ("use", `String "sig");
        ("alg", `String "ES256");
        ("kid", `String kb.ec_kid);
        ("x", `String (b64url ec_x));
        ("y", `String (b64url ec_y));
      ]
  in
  let ed_octets = Mirage_crypto_ec.Ed25519.pub_to_octets kb.ed_pub in
  let ed_jwk =
    `Assoc
      [
        ("kty", `String "OKP");
        ("crv", `String "Ed25519");
        ("use", `String "sig");
        ("alg", `String "EdDSA");
        ("kid", `String kb.ed_kid);
        ("x", `String (b64url ed_octets));
      ]
  in
  [
    rsa_jwk ~alg:"RS256" ~kid:kb.rsa_kid
      (Mirage_crypto_pk.Rsa.pub_of_priv kb.rsa_priv);
    ec_jwk;
    p384_jwk ~kid:kb.p384_kid kb.p384_pub;
    ed_jwk;
    rsa_jwk ~alg:"PS256" ~kid:kb.pss_kid
      (Mirage_crypto_pk.Rsa.pub_of_priv kb.pss_priv);
  ]

let jwks_json_of_keys bundles =
  `Assoc [ ("keys", `List (List.concat_map jwks_of_bundle bundles)) ]

let sign_jws ~alg ~kid payload sign =
  let header =
    `Assoc
      [ ("alg", `String alg); ("typ", `String "JWT"); ("kid", `String kid) ]
  in
  let encode json = b64url (Yojson.Safe.to_string json) in
  let signing_input = encode header ^ "." ^ encode payload in
  signing_input ^ "." ^ b64url (sign signing_input)

let sign_rs256 ?(alg = "RS256") ~key ~kid payload =
  sign_jws ~alg ~kid payload (fun input ->
      Mirage_crypto_pk.Rsa.PKCS1.sign ~hash:`SHA256 ~key (`Message input))

module Pss = Mirage_crypto_pk.Rsa.PSS (Digestif.SHA256)

let sign_ps256 ?(alg = "PS256") ?(slen = 32) ?(encode = Fun.id) ~key ~kid
    payload =
  sign_jws ~alg ~kid payload (fun input ->
      encode (Pss.sign ~slen ~key (`Message input)))

let sign_es256 ~key ~kid payload =
  sign_jws ~alg:"ES256" ~kid payload (fun input ->
      let digest = Digestif.SHA256.(digest_string input |> to_raw_string) in
      let r, s = Mirage_crypto_ec.P256.Dsa.sign ~key digest in
      r ^ s)

let sign_es384 ?(alg = "ES384") ?(encode = fun (r, s) -> r ^ s) ~key ~kid
    payload =
  sign_jws ~alg ~kid payload (fun input ->
      let digest = Digestif.SHA384.(digest_string input |> to_raw_string) in
      encode (Mirage_crypto_ec.P384.Dsa.sign ~key digest))

let sign_eddsa ?(alg = "EdDSA") ~key ~kid payload =
  sign_jws ~alg ~kid payload (Mirage_crypto_ec.Ed25519.sign ~key)

let sign_unsigned_alg ~alg ?kid payload =
  let hdr_fields =
    [ ("alg", `String alg); ("typ", `String "JWT") ]
    @ match kid with Some k -> [ ("kid", `String k) ] | None -> []
  in
  let h_b64 = b64url (Yojson.Safe.to_string (`Assoc hdr_fields)) in
  let p_b64 = b64url (Yojson.Safe.to_string payload) in
  h_b64 ^ "." ^ p_b64 ^ "." ^ b64url "fake-hmac-or-none-sig"

type token_alg =
  [ `RS256
  | `PS256
  | `ES256
  | `ES384
  | `EdDSA
  | `Ed25519
  | `Signed_by of Yojson.Safe.t -> string ]

let second_audience = "reports-api"

type code_record = {
  code_challenge : string;
  nonce : string;
  sub : string;
  email : string;
  email_verified : bool;
  alg : token_alg;
  forged : bool;
  extra_audience : string option;
}

type t = {
  port : int;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  client_id : string;
  client_secret : string;
  mu : Stdlib.Mutex.t;
  keys_ref : key_bundle list ref;
  jwks_override : Yojson.Safe.t option ref;
  jwks_requests : int Atomic.t;
  jwks_delay_s : float Atomic.t;
  codes : (string, code_record) Hashtbl.t;
  github_emails : (string * bool * bool) list ref;
  github_id : Yojson.Safe.t ref;
  stop_u : unit Eio.Promise.u;
  stop_once : bool Atomic.t;
}

let close t =
  if Atomic.compare_and_set t.stop_once false true then
    Eio.Promise.resolve t.stop_u ()

let parse_form_body raw =
  Uri.query_of_encoded raw
  |> List.filter_map (fun (k, vs) ->
      match vs with v :: _ -> Some (k, v) | [] -> None)

let start ~sw ~net ~clock ~client_id ~client_secret () =
  let listen_sock =
    Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listen_sock with
    | `Tcp (_, p) -> p
    | _ -> failwith "Oauth_mock_server: expected TCP port"
  in
  let stop_p, stop_u = Eio.Promise.create () in
  let initial_keys = generate_keys ~suffix:"v1" () in
  let t =
    {
      port;
      clock;
      client_id;
      client_secret;
      mu = Stdlib.Mutex.create ();
      keys_ref = ref [ initial_keys ];
      jwks_override = ref None;
      jwks_requests = Atomic.make 0;
      jwks_delay_s = Atomic.make 0.05;
      codes = Hashtbl.create 16;
      github_emails =
        ref
          [
            ("secondary@camavel.test", false, true);
            ("unverified@camavel.test", true, false);
            ("mona@camavel.test", true, true);
          ];
      github_id = ref (`Int 987654);
      stop_u;
      stop_once = Atomic.make false;
    }
  in
  let base = Printf.sprintf "http://127.0.0.1:%d" port in
  let handler req =
    let path = Camavel_http.Request.path req in
    match (Camavel_http.Request.meth req, path) with
    | Camavel_http.Method.GET, "/.well-known/openid-configuration" ->
        Camavel_http.Response.json Camavel_http.Status.ok
          (`Assoc
             [
               ("issuer", `String base);
               ("authorization_endpoint", `String (base ^ "/authorize"));
               ("token_endpoint", `String (base ^ "/token"));
               ("jwks_uri", `String (base ^ "/.well-known/jwks.json"));
               ("userinfo_endpoint", `String (base ^ "/userinfo"));
               ( "id_token_signing_alg_values_supported",
                 `List
                   (List.map
                      (fun alg -> `String alg)
                      [ "RS256"; "PS256"; "ES256"; "ES384"; "EdDSA"; "Ed25519" ])
               );
             ])
    | Camavel_http.Method.GET, "/.well-known/jwks.json" ->
        Atomic.incr t.jwks_requests;
        let json =
          Stdlib.Mutex.protect t.mu (fun () ->
              match !(t.jwks_override) with
              | Some json -> json
              | None -> jwks_json_of_keys !(t.keys_ref))
        in
        (* Long enough for concurrent callbacks to overlap. *)
        Eio.Time.sleep t.clock (Atomic.get t.jwks_delay_s);
        Camavel_http.Response.json Camavel_http.Status.ok json
    | Camavel_http.Method.GET, "/authorize" ->
        (* A page with links, so a browser test crosses sites by user action. *)
        let link label decision =
          let target =
            Uri.make ~path:"/approve"
              ~query:
                (("decision", [ decision ]) :: Camavel_http.Request.query req)
              ()
          in
          Printf.sprintf "<p><a href=\"%s\">%s</a></p>"
            (String.concat "&amp;"
               (String.split_on_char '&' (Uri.to_string target)))
            label
        in
        Camavel_http.Response.html Camavel_http.Status.ok
          ("<!doctype html><title>Test provider</title><h1>Test provider</h1>"
         ^ link "Approve" "approve"
          ^ link "Approve with PS256" "ps256"
          ^ link "Approve with a forged token" "forge"
          ^ link "Approve for a second audience" "two-audiences")
    | Camavel_http.Method.GET, "/approve" -> (
        let get = Camavel_http.Request.query_param req in
        match
          (get "redirect_uri", get "state", get "nonce", get "code_challenge")
        with
        | Some redirect_uri, Some state, Some nonce, Some code_challenge ->
            let code = Pkce.random_token ~bytes:16 () in
            let alg, user =
              match get "decision" with
              | Some "ps256" -> (`PS256, "browser-ps256")
              | Some "two-audiences" -> (`ES384, "browser-audiences")
              | _ -> (`ES384, "browser")
            in
            Stdlib.Mutex.protect t.mu (fun () ->
                Hashtbl.replace t.codes code
                  {
                    code_challenge;
                    nonce;
                    sub = user ^ "-user";
                    email = user ^ "@camavel.test";
                    email_verified = true;
                    alg;
                    forged = get "decision" = Some "forge";
                    extra_audience =
                      (if get "decision" = Some "two-audiences" then
                         Some second_audience
                       else None);
                  });
            Camavel_http.Response.redirect ~status:Camavel_http.Status.found
              (Uri.to_string
                 (Uri.add_query_params'
                    (Uri.of_string redirect_uri)
                    [ ("code", code); ("state", state) ]))
        | _ -> Camavel_http.Response.empty Camavel_http.Status.bad_request)
    | Camavel_http.Method.POST, "/token" -> (
        let body = Camavel_http.Request.body req in
        let form = parse_form_body body in
        let get k = List.assoc_opt k form in
        match
          (get "code", get "client_id", get "client_secret", get "code_verifier")
        with
        | Some code, Some cid, Some csec, Some verifier
          when String.equal cid t.client_id && Eqaf.equal csec t.client_secret
          -> (
            let rec_opt =
              Stdlib.Mutex.protect t.mu (fun () ->
                  let opt = Hashtbl.find_opt t.codes code in
                  Hashtbl.remove t.codes code;
                  opt)
            in
            match rec_opt with
            | None ->
                Camavel_http.Response.json Camavel_http.Status.bad_request
                  (`Assoc [ ("error", `String "invalid_grant") ])
            | Some cr ->
                let computed = Pkce.compute_s256_challenge verifier in
                if not (String.equal computed cr.code_challenge) then
                  Camavel_http.Response.json Camavel_http.Status.bad_request
                    (`Assoc
                       [
                         ("error", `String "invalid_grant");
                         ("error_description", `String "PKCE S256 mismatch");
                       ])
                else
                  let now_s = Eio.Time.now t.clock in
                  let active =
                    Stdlib.Mutex.protect t.mu (fun () -> List.hd !(t.keys_ref))
                  in
                  let audience =
                    let own = `String t.client_id in
                    match cr.extra_audience with
                    | None -> [ ("aud", own) ]
                    | Some extra ->
                        [ ("aud", `List [ own; `String extra ]); ("azp", own) ]
                  in
                  let claims =
                    `Assoc
                      (audience
                      @ [
                          ("iss", `String base);
                          ("sub", `String cr.sub);
                          ("exp", `Float (now_s +. 3600.0));
                          ("iat", `Float now_s);
                          ("nonce", `String cr.nonce);
                          ("email", `String cr.email);
                          ("email_verified", `Bool cr.email_verified);
                          ("name", `String "OAuth Test User");
                          ( "picture",
                            `String "https://cdn.camavel.test/avatar.png" );
                        ])
                  in
                  let id_tok =
                    match cr.alg with
                    | `Signed_by sign -> sign claims
                    | `RS256 ->
                        sign_rs256 ~key:active.rsa_priv ~kid:active.rsa_kid
                          claims
                    | `PS256 ->
                        sign_ps256 ~key:active.pss_priv ~kid:active.pss_kid
                          claims
                    | `ES256 ->
                        sign_es256 ~key:active.ec_priv ~kid:active.ec_kid claims
                    | `ES384 ->
                        let key =
                          if cr.forged then
                            fst (Mirage_crypto_ec.P384.Dsa.generate ())
                          else active.p384_priv
                        in
                        sign_es384 ~key ~kid:active.p384_kid claims
                    | `EdDSA ->
                        sign_eddsa ~key:active.ed_priv ~kid:active.ed_kid claims
                    | `Ed25519 ->
                        sign_eddsa ~alg:"Ed25519" ~key:active.ed_priv
                          ~kid:active.ed_kid claims
                  in
                  Camavel_http.Response.json Camavel_http.Status.ok
                    (`Assoc
                       [
                         ("access_token", `String "gho_secret_access_tok_999");
                         ("token_type", `String "Bearer");
                         ("expires_in", `Int 3600);
                         ("refresh_token", `String "rt_secret_refresh_tok_888");
                         ("id_token", `String id_tok);
                         ("scope", `String "openid email profile");
                       ]))
        | _ ->
            Camavel_http.Response.json Camavel_http.Status.unauthorized
              (`Assoc [ ("error", `String "invalid_client") ]))
    | Camavel_http.Method.GET, "/user" -> (
        match Camavel_http.Request.header req "Authorization" with
        | Some auth when String.starts_with ~prefix:"Bearer " auth ->
            Camavel_http.Response.json Camavel_http.Status.ok
              (`Assoc
                 [
                   ("id", Stdlib.Mutex.protect t.mu (fun () -> !(t.github_id)));
                   ("login", `String "octocat");
                   ("name", `String "Mona Octocat");
                   ("avatar_url", `String "https://avatars.camavel.test/987654");
                 ])
        | _ -> Camavel_http.Response.empty Camavel_http.Status.unauthorized)
    | Camavel_http.Method.GET, "/user/emails" -> (
        match Camavel_http.Request.header req "Authorization" with
        | Some auth when String.starts_with ~prefix:"Bearer " auth ->
            let emails =
              Stdlib.Mutex.protect t.mu (fun () -> !(t.github_emails))
            in
            let json_list =
              List.map
                (fun (em, primary, verified) ->
                  `Assoc
                    [
                      ("email", `String em);
                      ("primary", `Bool primary);
                      ("verified", `Bool verified);
                    ])
                emails
            in
            Camavel_http.Response.json Camavel_http.Status.ok (`List json_list)
        | _ -> Camavel_http.Response.empty Camavel_http.Status.unauthorized)
    | _ -> Camavel_http.Response.empty Camavel_http.Status.not_found
  in
  let ready_p, ready_u = Eio.Promise.create () in
  Eio.Switch.on_release sw (fun () -> close t);
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Camavel_http.Server.serve_socket ~sw ~clock
        ~config:
          { Camavel_http.Server.Config.default with shutdown_drain_s = 0.5 }
        ~socket:
          (listen_sock
            :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t)
        ~stop:stop_p
        ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
        handler;
      `Stop_daemon);
  Eio.Promise.await ready_p;
  t

let port t = t.port
let base_url t = Printf.sprintf "http://127.0.0.1:%d" t.port
let issuer t = base_url t

let register_auth_code t ~code ~code_challenge ~nonce ~sub ~email
    ~email_verified ?(alg = `RS256) ?extra_audience () =
  Stdlib.Mutex.protect t.mu (fun () ->
      Hashtbl.replace t.codes code
        {
          code_challenge;
          nonce;
          sub;
          email;
          email_verified;
          alg;
          forged = false;
          extra_audience;
        })

let jwks_requests t = Atomic.get t.jwks_requests
let set_jwks_delay t seconds = Atomic.set t.jwks_delay_s seconds

let set_jwks t json =
  Stdlib.Mutex.protect t.mu (fun () -> t.jwks_override := json)

let signing_keys t = Stdlib.Mutex.protect t.mu (fun () -> List.hd !(t.keys_ref))

let rotate_keys ?(suffix = "v2") t =
  let fresh = generate_keys ~suffix () in
  Stdlib.Mutex.protect t.mu (fun () -> t.keys_ref := [ fresh ])

let set_github_emails t list =
  Stdlib.Mutex.protect t.mu (fun () -> t.github_emails := list)

let set_github_id t id = Stdlib.Mutex.protect t.mu (fun () -> t.github_id := id)
