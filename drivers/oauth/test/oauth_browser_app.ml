(* MIT License. A small application and OIDC provider for the browser sign-in
   check. The application is opened as localhost and the provider as 127.0.0.1,
   so the browser treats the round trip as cross-site. *)

open Camavel_driver_oauth
module Http = Camavel_http

let page title body =
  Http.Response.html Http.Status.ok
    (Printf.sprintf "<!doctype html><title>%s</title><h1>%s</h1>%s" title title
       body)

let users_sql =
  "CREATE TABLE users (id TEXT PRIMARY KEY, email TEXT NOT NULL UNIQUE, \
   password_hash TEXT NOT NULL, email_verified_at TEXT, created_at TEXT NOT \
   NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))"

let exec_ddl pool sql =
  String.split_on_char ';' sql
  |> List.map String.trim
  |> List.filter (fun stmt -> stmt <> "")
  |> List.iter (fun stmt ->
      Camavel_db.Query.On_pool.exec ~name:"browser_app.ddl" pool
        Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) @@ stmt)
        ())

let handler ~clock ~pool ~client ~rs256_only_client ~ps256_client
    ~two_audiences_client =
  let next = Atomic.make 1 in
  let uuid () =
    Printf.sprintf "44444444-4444-4444-8444-%012d" (Atomic.fetch_and_add next 1)
  in
  let new_user_id () =
    Result.get_ok (Camavel_shared.Ids.User_id.of_string (uuid ()))
  in
  let callback client ~session req =
    match Oauth_client.complete_callback client ~session req with
    | Error err ->
        page "Sign-in failed"
          (Format.asprintf "<p data-testid=\"error\">%a</p>"
             Oauth_client.pp_error err)
    | Ok (profile, mode, redirect_to) -> (
        match
          Oauth_identities.resolve_and_sign_in ~pool ~clock ~session
            ~new_user_id ~new_identity_id:uuid ~mode profile
        with
        | Ok _ ->
            Http.Response.redirect ~status:Http.Status.see_other
              (Option.value ~default:"/" redirect_to)
        | Error err ->
            page "Sign-in failed"
              (Format.asprintf "<p data-testid=\"error\">%a</p>"
                 Oauth_identities.pp_link_error err))
  in
  fun req ->
    let session = Http.Session_store.Middleware.require_session req in
    match (Http.Request.meth req, Http.Request.path req) with
    | GET, "/" -> (
        match Http.Session.principal session with
        | None ->
            page "Signed out"
              "<p><a href=\"/auth/start\">Sign in</a></p><p><a \
               href=\"/auth/rs256-only/start\">Sign in with RS256 \
               only</a></p><p><a href=\"/auth/ps256/start\">Sign in with \
               PS256</a></p><p><a href=\"/auth/two-audiences/start\">Sign in \
               with a trusted audience</a></p>"
        | Some principal ->
            page "Signed in"
              (Printf.sprintf "<p data-testid=\"email\">%s</p>" principal.email)
        )
    | GET, "/auth/start" ->
        Oauth_client.begin_authorization client ~session ~redirect_to:"/" ()
    | GET, "/auth/callback" -> callback client ~session req
    | GET, "/auth/rs256-only/start" ->
        Oauth_client.begin_authorization rs256_only_client ~session
          ~redirect_to:"/" ()
    | GET, "/auth/rs256-only/callback" ->
        callback rs256_only_client ~session req
    | GET, "/auth/ps256/start" ->
        Oauth_client.begin_authorization ps256_client ~session ~redirect_to:"/"
          ()
    | GET, "/auth/ps256/callback" -> callback ps256_client ~session req
    | GET, "/auth/two-audiences/start" ->
        Oauth_client.begin_authorization two_audiences_client ~session
          ~redirect_to:"/" ()
    | GET, "/auth/two-audiences/callback" ->
        callback two_audiences_client ~session req
    | _ -> Http.Response.empty Http.Status.not_found

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let client_id = "browser-client" and raw_secret = "browser-client-secret" in
  let provider =
    Oauth_mock_server.start ~sw ~net ~clock ~client_id ~client_secret:raw_secret
      ()
  in
  let socket =
    Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> failwith "expected a TCP port"
  in
  let origin = Printf.sprintf "http://localhost:%d" port in
  let client ?id_token_policy ?trusted_audiences ~name path =
    match
      Provider.oidc_discover ~net ~clock ~name
        ~issuer:(Oauth_mock_server.issuer provider)
        ~client_id
        ~client_secret:
          (Result.get_ok (Camavel.Secret.of_nonempty_token raw_secret))
        ~redirect_uri:(Uri.of_string (origin ^ path))
        ?id_token_policy ?trusted_audiences ~allow_insecure_http_for_tests:true
        ()
    with
    | Ok config -> Oauth_client.create ~net ~clock config
    | Error msg -> failwith msg
  in
  let rs256_only_client =
    client ~name:"rs256-only" "/auth/rs256-only/callback"
      ~id_token_policy:
        (Result.get_ok (Jwk_verify.Policy.of_algs [ Jwk_verify.RS256 ]))
  in
  let ps256_client =
    client ~name:"ps256" "/auth/ps256/callback"
      ~id_token_policy:
        (Result.get_ok (Jwk_verify.Policy.of_algs [ Jwk_verify.PS256 ]))
  in
  let two_audiences_client =
    client ~name:"two-audiences" "/auth/two-audiences/callback"
      ~trusted_audiences:[ "reports-api" ]
  in
  let client = client ~name:"browser" "/auth/callback" in
  let database = Filename.temp_file "camavel_oauth_browser_" ".sqlite3" in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun suffix ->
          try Unix.unlink (database ^ suffix) with Unix.Unix_error _ -> ())
        [ ""; "-wal"; "-shm" ])
    (fun () ->
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config:
          (Camavel_db.Pool.default_config
             (Uri.of_string ("sqlite3://" ^ database)))
        (fun pool ->
          exec_ddl pool users_sql;
          exec_ddl pool Oauth_identities.Migration.sqlite_sql;
          let stop, stop_u = Eio.Promise.create () in
          Eio.Fiber.fork_daemon ~sw (fun () ->
              (* The browser script closes standard input to stop the server. *)
              let buffer = Cstruct.create 1 in
              (try
                 while true do
                   ignore (Eio.Flow.single_read (Eio.Stdenv.stdin env) buffer)
                 done
               with End_of_file -> ());
              Eio.Promise.resolve stop_u ();
              `Stop_daemon);
          let store = Http.Session_store.in_memory () in
          Http.Server.serve_socket ~sw ~clock
            ~config:{ Http.Server.Config.default with shutdown_drain_s = 0.5 }
            ~socket:
              (socket
                :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty
                   Eio.Resource.t)
            ~stop
            ~on_ready:(fun () -> Printf.printf "ready %s\n%!" origin)
            (Http.Session_store.Middleware.wrap ~store ~clock
               ~secure_cookies:false
               (handler ~clock ~pool ~client ~rs256_only_client ~ps256_client
                  ~two_audiences_client));
          Oauth_mock_server.close provider))
