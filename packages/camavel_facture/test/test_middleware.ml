(* MIT License. Runtime tests for Camavel_facture.Middleware.billing_scope. *)

open Camavel_facture
open Camavel_facture_testing
open Camavel_test

let user_id_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e92"
let user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_s)

let principal : Camavel_http.Session.Principal.t =
  {
    user_id;
    email = "pro@example.test";
    email_verified_at = Some "2026-12-14T00:00:00Z";
  }

let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-facture-mw-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let write name contents =
    let path = Filename.concat dir name in
    let oc = open_out_bin path in
    output_string oc contents;
    close_out oc
  in
  write "0000_create_users.sql"
    "CREATE TABLE users (id UUID PRIMARY KEY, email TEXT NOT NULL UNIQUE, \
     password_hash TEXT NOT NULL, email_verified_at TIMESTAMPTZ, created_at \
     TIMESTAMPTZ NOT NULL DEFAULT now());\n";
  write "0000_create_users.sqlite.sql"
    "CREATE TABLE users (id TEXT PRIMARY KEY, email TEXT NOT NULL UNIQUE, \
     password_hash TEXT NOT NULL, email_verified_at TEXT, created_at TEXT NOT \
     NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')));\n";
  write "0001_create_billing_tables.sql" Store.Migration.postgres_sql;
  write "0001_create_billing_tables.sqlite.sql" Store.Migration.sqlite_sql;
  dir

let pro_route =
  Camavel_shared.Route.make ~name:"pro.analytics"
    ~group:Camavel_shared.Route.Group.Web ~meth:Camavel_shared.Route.Method.GET
    ~access:Camavel_shared.Route.Auth.Verified
    Camavel_shared.Route.Path.(s "analytics")

let webhook_route =
  Camavel_shared.Route.make ~name:"stripe.webhook"
    ~group:Camavel_shared.Route.Group.Web ~meth:Camavel_shared.Route.Method.POST
    ~access:Camavel_shared.Route.Auth.Public
    Camavel_shared.Route.Path.(s "webhooks" / "stripe")

let test_billing_scope_and_webhook_route () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      Camavel_db.Pool.with_connection pool (fun conn ->
          ignore
            (Camavel_db.Pool.Internal.exec_oneshot conn
               (Printf.sprintf
                  "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
                   'pro@example.test', 'x')"
                  user_id_s)));
      let fake = Fake_stripe.create ~clock ~livemode:false () in
      let service =
        Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
          ~secret_key:(Fake_stripe.secret_key fake)
          ~webhook_secret:(Fake_stripe.webhook_secret fake)
          ~execution_mode:Stripe.Config.Inline_in_request ()
      in
      let current_principal = ref None in
      let load_principal _req = !current_principal in
      let entries =
        [
          Stripe.Webhook.route ~service webhook_route;
          Middleware.billing_scope ~service ~load_principal
            ~owner_of_principal:Billable.of_principal
            ~on_unentitled:
              (Middleware.redirect_to_upgrade ~path:"/settings/billing")
            [
              Middleware.requires
                (Entitlement.subscribed ~allow_grace:true ())
                (Camavel_http.Router.verified pro_route (fun () _vp () _req ->
                     Camavel_http.Response.text Camavel_http.Status.ok
                       "analytics-unlocked"));
            ];
        ]
      in
      let handler =
        Camavel_http.Router.dispatch ~env:() ~load_principal
          ~on_unauthenticated:(fun _ _ ->
            Camavel_http.Response.empty Camavel_http.Status.unauthorized)
          ~on_unverified:(fun _ _ ->
            Camavel_http.Response.empty Camavel_http.Status.forbidden)
          entries
      in

      (* Verify webhook route is Csrf.Exempt_stateless *)
      let wh_req =
        Camavel_http.Request.make_test Camavel_http.Method.POST
          "/webhooks/stripe"
      in
      Alcotest.(check bool)
        "webhook route is Csrf.Exempt_stateless" true
        (Camavel_http.Router.csrf_policy_for_request entries wh_req
        = Camavel_http.Csrf.Exempt_stateless);

      (* 1. Unauthenticated request blocked with 401 *)
      let req_html =
        Camavel_http.Request.make_test Camavel_http.Method.GET "/analytics"
      in
      Alcotest.(check int)
        "unauthenticated blocked" 401
        (Camavel_http.Response.status (handler req_html));

      (* 2. Authenticated but unsubscribed -> redirected 303 to /settings/billing *)
      current_principal := Some principal;
      let resp_unentitled = handler req_html in
      Alcotest.(check int)
        "unsubscribed redirected" 303
        (Camavel_http.Response.status resp_unentitled);
      Alcotest.(check (option string))
        "Location is /settings/billing" (Some "/settings/billing")
        (Camavel_http.Response.header resp_unentitled "Location");

      (* JSON client receives 403 instead of redirect *)
      let req_json =
        Camavel_http.Request.make_test
          ~headers:[ ("Accept", "application/json") ]
          Camavel_http.Method.GET "/analytics"
      in
      Alcotest.(check int)
        "unsubscribed JSON gets 403" 403
        (Camavel_http.Response.status (handler req_json));

      (* 3. Subscribe via Checkout + webhook -> analytics route unlocks with 200 *)
      let price = Ids.Price_id.of_string_exn "price_pro_1" in
      let started =
        Result.get_ok
          (Stripe.Checkout.start_subscription service
             ~owner:(Billable.user user_id)
             ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
             ~success_url:"https://app.example.test/ok"
             ~cancel_url:"https://app.example.test/cancel" ())
      in
      let wh_resp =
        Fake_stripe.deliver_checkout_completed fake ~service
          ~session_id:started.stripe_id ()
      in
      Alcotest.(check int)
        "webhook ok" 200
        (Camavel_http.Response.status wh_resp);
      let resp_ok = handler req_html in
      Alcotest.(check int)
        "entitled user gets 200" 200
        (Camavel_http.Response.status resp_ok);
      Alcotest.(check string)
        "handler body" "analytics-unlocked"
        (Camavel_http.Response.body_string resp_ok);

      (* 4. GDPR Privacy.unlink_billable removes active entitlement immediately *)
      Alcotest.(check bool)
        "unlink_billable succeeded" true
        (Stripe.Privacy.unlink_billable service ~owner:(Billable.user user_id));
      Alcotest.(check int)
        "unlinked user loses access" 303
        (Camavel_http.Response.status (handler req_html)))

let () =
  Mirage_crypto_rng_unix.use_default ();
  Alcotest.run "camavel_facture_middleware"
    [
      ( "middleware",
        [
          Alcotest.test_case "billing_scope entitlement gating & webhook route"
            `Quick test_billing_scope_and_webhook_route;
        ] );
    ]
