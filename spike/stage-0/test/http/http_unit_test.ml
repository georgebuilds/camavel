module Http = App.Framework.Http
module Session = App.Framework.Session
module Csrf = App.Framework.Csrf
module Inertia = App.Framework.Inertia
module Contract_yojson = App.Framework.Contract_yojson
module Contract_ts = App.Framework.Contract_ts
module Db = App.Framework.Db

let ok_exn = function
  | Ok v -> v
  | Error msg -> Alcotest.fail msg

(* ---------------- QCheck2 properties (500 cases each) ---------------- *)

let gen_non_empty_ascii =
  QCheck.Gen.(
    let* len = int_range 1 32 in
    let* chars =
      list_size (return len) (map Char.chr (int_range 33 126))
    in
    return (String.of_seq (List.to_seq chars)))

let arb_ascii_token = QCheck.make ~print:QCheck.Print.string gen_non_empty_ascii

let gen_team_slug =
  QCheck.Gen.(
    let alpha_num =
      let chars = "abcdefghijklmnopqrstuvwxyz0123456789" in
      map (fun i -> chars.[i]) (int_range 0 (String.length chars - 1))
    in
    let mid_char =
      let chars = "abcdefghijklmnopqrstuvwxyz0123456789-" in
      map (fun i -> chars.[i]) (int_range 0 (String.length chars - 1))
    in
    let* first = alpha_num in
    let* mid_len = int_range 0 12 in
    let* mid = list_size (return mid_len) mid_char in
    let* last = alpha_num in
    return (String.of_seq (List.to_seq (first :: mid @ [ last ]))))

let arb_team_slug = QCheck.make ~print:QCheck.Print.string gen_team_slug

let gen_patch_string =
  QCheck.Gen.(
    oneof
      [
        return Shared.Patch.Keep;
        return Shared.Patch.Clear;
        map (fun s -> Shared.Patch.Set s) string_printable;
      ])

let arb_patch_string =
  QCheck.make
    ~print:(function
      | Shared.Patch.Keep -> "Keep"
      | Shared.Patch.Clear -> "Clear"
      | Shared.Patch.Set s -> Printf.sprintf "Set(%S)" s)
    gen_patch_string

let test_qcheck_patch_roundtrip () =
  let arb =
    QCheck.quad arb_patch_string arb_patch_string arb_patch_string QCheck.int32
  in
  let prop =
    QCheck.Test.make ~count:500 ~name:"Patch 3-state JSON round-trip" arb
      (fun (title, subtitle, body, ver_i32) ->
        let version = ok_exn (Shared.Ids.Int32_count.of_int32 ver_i32) in
        let input : Shared.Posts_contract.update_post_input =
          { title; subtitle; body; version }
        in
        let json = Contract_yojson.encode Shared.Posts_contract.update_post_input input in
        let key_checks =
          match json with
          | `Assoc kvs ->
              let check_key k p =
                match p, List.assoc_opt k kvs with
                | Shared.Patch.Keep, None -> true
                | Shared.Patch.Clear, Some `Null -> true
                | Shared.Patch.Set s, Some (`String s2) -> String.equal s s2
                | _ -> false
              in
              check_key "title" title && check_key "subtitle" subtitle && check_key "body" body
          | _ -> false
        in
        match Contract_yojson.decode Shared.Posts_contract.update_post_input json with
        | Ok decoded ->
            key_checks
            && Shared.Patch.equal String.equal title decoded.title
            && Shared.Patch.equal String.equal subtitle decoded.subtitle
            && Shared.Patch.equal String.equal body decoded.body
            && Shared.Ids.Int32_count.equal version decoded.version
        | Error _ -> false)
  in
  QCheck.Test.check_exn prop

let gen_rfc3339_utc =
  QCheck.Gen.(
    let* year = int_range 2000 2035 in
    let* month = int_range 1 12 in
    let* day = int_range 1 28 in
    let* hh = int_range 0 23 in
    let* mm = int_range 0 59 in
    let* ss = int_range 0 59 in
    return (Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" year month day hh mm ss))

let gen_iso_date =
  QCheck.Gen.(
    let* year = int_range 1970 2099 in
    let* month = int_range 1 12 in
    let* day = int_range 1 28 in
    return (Printf.sprintf "%04d-%02d-%02d" year month day))

let test_qcheck_variant_roundtrip () =
  let gen_status =
    QCheck.Gen.(
      oneof
        [
          return Shared.Posts_contract.Draft;
          map (fun ts -> Shared.Posts_contract.Published { published_at = ts }) gen_rfc3339_utc;
        ])
  in
  let arb = QCheck.make gen_status in
  let prop =
    QCheck.Test.make ~count:500 ~name:"Tagged Variant round-trip" arb (fun st ->
      let json = Contract_yojson.encode Shared.Posts_contract.post_status_dto st in
      match Contract_yojson.decode Shared.Posts_contract.post_status_dto json with
      | Ok decoded -> decoded = st
      | Error _ -> false)
  in
  QCheck.Test.check_exn prop;
  (* Unknown discriminator tag rejected *)
  let bad = `Assoc [ ("kind", `String "archived") ] in
  Alcotest.(check bool) "unknown variant tag rejected" true
    (Result.is_error (Contract_yojson.decode Shared.Posts_contract.post_status_dto bad))

let test_qcheck_branded_ids () =
  let prop_post =
    QCheck.Test.make ~count:500 ~name:"Post_id round-trip" arb_ascii_token (fun s ->
      let codec = Shared.Contract.id (module Shared.Ids.Post_id) in
      match Shared.Ids.Post_id.of_string s with
      | Error _ -> false
      | Ok id -> (
          let j = Contract_yojson.encode codec id in
          match Contract_yojson.decode codec j with
          | Ok id2 -> Shared.Ids.Post_id.equal id id2
          | Error _ -> false))
  in
  let prop_team =
    QCheck.Test.make ~count:500 ~name:"Team_slug round-trip" arb_team_slug (fun s ->
      let codec = Shared.Contract.id (module Shared.Ids.Team_slug) in
      match Shared.Ids.Team_slug.of_string s with
      | Error _ -> false
      | Ok slug -> (
          let j = Contract_yojson.encode codec slug in
          match Contract_yojson.decode codec j with
          | Ok slug2 -> Shared.Ids.Team_slug.equal slug slug2
          | Error _ -> false))
  in
  QCheck.Test.check_exn prop_post;
  QCheck.Test.check_exn prop_team

let test_qcheck_int32_and_bigint () =
  let prop_i32 =
    QCheck.Test.make ~count:500 ~name:"Int32_count round-trip" QCheck.int32 (fun n ->
      let c = ok_exn (Shared.Ids.Int32_count.of_int32 n) in
      let j = Contract_yojson.encode Shared.Contract.int32_count c in
      let reparsed = Yojson.Safe.from_string (Yojson.Safe.to_string j) in
      match Contract_yojson.decode Shared.Contract.int32_count reparsed with
      | Ok c2 -> Shared.Ids.Int32_count.equal c c2
      | Error _ -> false)
  in
  let prop_i64 =
    QCheck.Test.make ~count:500 ~name:"Int64_bigint round-trip" QCheck.int64 (fun n ->
      let j = Contract_yojson.encode Shared.Contract.int64_bigint n in
      let shape_ok =
        match j with
        | `Assoc [ ("$bigint", `String s) ] -> String.equal s (Int64.to_string n)
        | _ -> false
      in
      let dec_obj = Contract_yojson.decode Shared.Contract.int64_bigint j in
      let dec_str = Contract_yojson.decode Shared.Contract.int64_bigint (`String (Int64.to_string n)) in
      shape_ok && dec_obj = Ok n && dec_str = Ok n)
  in
  QCheck.Test.check_exn prop_i32;
  QCheck.Test.check_exn prop_i64;
  (* Out of int32 range rejected *)
  let too_big = `Intlit "2147483648" in
  Alcotest.(check bool) "int32 overflow rejected" true
    (Result.is_error (Contract_yojson.decode Shared.Contract.int32_count too_big))

let test_qcheck_dates_and_times () =
  let prop_date =
    QCheck.Test.make ~count:500 ~name:"Iso_date round-trip" (QCheck.make gen_iso_date)
      (fun d ->
        let j = Contract_yojson.encode Shared.Contract.iso_date d in
        Contract_yojson.decode Shared.Contract.iso_date j = Ok d)
  in
  let prop_ts =
    QCheck.Test.make ~count:500 ~name:"Rfc3339_utc round-trip" (QCheck.make gen_rfc3339_utc)
      (fun ts ->
        let j = Contract_yojson.encode Shared.Contract.rfc3339_utc ts in
        Contract_yojson.decode Shared.Contract.rfc3339_utc j = Ok ts)
  in
  QCheck.Test.check_exn prop_date;
  QCheck.Test.check_exn prop_ts;
  Alcotest.(check bool) "invalid calendar date rejected" true
    (Result.is_error (Contract_yojson.decode Shared.Contract.iso_date (`String "2026-02-30")));
  Alcotest.(check bool) "non-UTC timestamp rejected" true
    (Result.is_error
       (Contract_yojson.decode Shared.Contract.rfc3339_utc (`String "2026-12-05T10:00:00+02:00")))

let test_qcheck_route_roundtrip () =
  let prop =
    QCheck.Test.make ~count:500 ~name:"Route.url / Route.match_path round-trip"
      arb_ascii_token (fun raw ->
        let pid = ok_exn (Shared.Ids.Post_id.of_string raw) in
        let url = Shared.Route.url Shared.Web_paths.posts_edit pid in
        match Shared.Route.match_path Shared.Web_paths.posts_edit (url ^ "?tab=1") with
        | Some matched -> Shared.Ids.Post_id.equal pid matched
        | None -> false)
  in
  QCheck.Test.check_exn prop

let contains_sub hay needle =
  let hlen = String.length hay and nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let found = ref false in
    for i = 0 to hlen - nlen do
      if (not !found) && String.sub hay i nlen = needle then found := true
    done;
    !found

let test_qcheck_escape_json_for_script () =
  let gen_hostile =
    QCheck.Gen.(
      let* base = string in
      let* prefix =
        oneof_list
          [
            "</script><img src=x onerror=alert(1)>";
            "<!-- comment -->";
            "\xe2\x80\xa8line-sep\xe2\x80\xa9para-sep";
            "a & b < c > d";
            "";
          ]
      in
      return (prefix ^ base))
  in
  let prop =
    QCheck.Test.make ~count:500 ~name:"escape_json_for_script XSS safety"
      (QCheck.make gen_hostile) (fun s ->
        let escaped = Inertia.escape_json_for_script (`Assoc [ ("title", `String s) ]) in
        let no_raw_lt = not (String.contains escaped '<') in
        let no_raw_gt = not (String.contains escaped '>') in
        let no_raw_amp = not (String.contains escaped '&') in
        let no_u2028 = not (contains_sub escaped "\xe2\x80\xa8") in
        let no_u2029 = not (contains_sub escaped "\xe2\x80\xa9") in
        let valid_json =
          try
            ignore (Yojson.Safe.from_string escaped);
            true
          with _ -> false
        in
        no_raw_lt && no_raw_gt && no_raw_amp && no_u2028 && no_u2029 && valid_json)
  in
  QCheck.Test.check_exn prop

(* ---------------- Access-indexed routing, Inertia, CSRF, Session DB ---------------- *)

let test_access_indexed_router () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let verified_route =
    Shared.Route.make ~name:"admin.audit" ~group:Shared.Route.Group.Web
      ~meth:Shared.Route.Method.GET ~access:Shared.Route.Auth.Verified
      (Shared.Route.Path.s "audit")
  in
  let seen_email = ref "" in
  let seen_verified_at = ref "" in
  let bindings =
    [
      Http.Router.authenticated Shared.Web_paths.posts_index (fun () principal () _req ->
        seen_email := principal.email;
        Http.Response.text Http.Status.ok principal.email);
      Http.Router.verified verified_route (fun () vp () _req ->
        seen_verified_at := Session.Verified_principal.verified_at vp;
        Http.Response.text Http.Status.ok "verified-ok");
    ]
  in
  let uid = ok_exn (Shared.Ids.User_id.of_string "01950000-0000-7000-8000-000000000010") in
  let unverified_p : Session.Principal.t =
    { user_id = uid; email = "unverified@example.com"; email_verified_at = None }
  in
  let verified_p : Session.Principal.t =
    {
      user_id = uid;
      email = "verified@example.com";
      email_verified_at = Some "2026-12-05T12:00:00Z";
    }
  in
  let make_handler p_opt =
    Http.Router.dispatch ~env:()
      ~load_principal:(fun _ -> p_opt)
      ~on_unauthenticated:(fun _ _ -> Http.Response.empty Http.Status.unauthorized)
      ~on_unverified:(fun _ _ -> Http.Response.empty Http.Status.forbidden)
      bindings
  in
  let r_unauth = make_handler None (Http.Request.make_test ~sw GET "/posts") in
  Alcotest.(check int) "unauthenticated blocked" 401 r_unauth.status;
  let r_auth = make_handler (Some unverified_p) (Http.Request.make_test ~sw GET "/posts") in
  Alcotest.(check int) "authenticated injected" 200 r_auth.status;
  Alcotest.(check string) "principal email injected" "unverified@example.com" !seen_email;
  let r_unver = make_handler (Some unverified_p) (Http.Request.make_test ~sw GET "/audit") in
  Alcotest.(check int) "unverified rejected" 403 r_unver.status;
  let r_ver = make_handler (Some verified_p) (Http.Request.make_test ~sw GET "/audit") in
  Alcotest.(check int) "verified injected" 200 r_ver.status;
  Alcotest.(check string) "verified_at preserved" "2026-12-05T12:00:00Z" !seen_verified_at

let test_inertia_protocol_rules () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  (* 303 coercion for PUT, PATCH, DELETE, QUERY *)
  List.iter
    (fun (meth, expected) ->
      let req = Http.Request.make_test ~sw meth "/posts/1" in
      let resp = Inertia.redirect ~req ~location:"/posts" in
      Alcotest.(check int)
        ("redirect status for " ^ Shared.Route.Method.to_string meth)
        expected resp.status)
    [
      (Shared.Route.Method.GET, 302);
      (Shared.Route.Method.POST, 302);
      (Shared.Route.Method.PUT, 303);
      (Shared.Route.Method.PATCH, 303);
      (Shared.Route.Method.DELETE, 303);
      (Shared.Route.Method.QUERY, 303);
    ];
  (* Version mismatch returns 409 + X-Inertia-Location *)
  let cfg : Inertia.Config.t =
    {
      app_id = "app";
      asset_version = (fun () -> "v2");
      entry_js = "/build/app.js";
      entry_css = [];
      dev_vite_origin = None;
      render_root = App.Application.default_render_root;
    }
  in
  let req_stale =
    Http.Request.make_test ~sw
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Version", "v1") ]
      GET "/posts?page=2"
  in
  (match Inertia.check_version cfg req_stale with
   | Some resp ->
       Alcotest.(check int) "409 conflict" 409 resp.status;
       Alcotest.(check (option string)) "X-Inertia-Location" (Some "/posts?page=2")
         (Http.Headers.get resp.headers "X-Inertia-Location")
   | None -> Alcotest.fail "Expected 409 Conflict");
  (* Vary header merges case-insensitively without overwriting Accept-Encoding *)
  let resp =
    Http.Response.empty Http.Status.ok
    |> Http.Response.with_header "Vary" "Accept-Encoding"
    |> Http.Response.add_vary "X-Inertia"
    |> Http.Response.add_vary "x-inertia"
  in
  Alcotest.(check (option string)) "merged Vary" (Some "Accept-Encoding, X-Inertia")
    (Http.Headers.get resp.headers "Vary")

let test_csrf_and_session_flags () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let store = Session.Store.in_memory () in
  let session, raw_tok = Session.Store.load_or_create store ~cookie_token:None in
  let session2, raw_tok2 = Session.Store.load_or_create store ~cookie_token:None in
  Alcotest.(check bool) "random tokens distinct" false (String.equal raw_tok raw_tok2);
  Alcotest.(check bool) "random csrf secrets distinct" false
    (String.equal (Session.csrf_secret session) (Session.csrf_secret session2));
  let cookie_hdr = Session.cookie_header ~secure:true raw_tok in
  Alcotest.(check bool) "HttpOnly flag" true (contains_sub cookie_hdr "HttpOnly");
  Alcotest.(check bool) "SameSite=Lax flag" true (contains_sub cookie_hdr "SameSite=Lax");
  Alcotest.(check bool) "Secure flag" true (contains_sub cookie_hdr "Secure");
  Alcotest.(check string) "form field name" "_csrf" Csrf.form_field_name;
  Alcotest.(check string) "header name" "X-CSRF-Token" Csrf.header_name;
  let tok_str = Csrf.token_to_string (Csrf.token session) in
  let allowed = [ "http://127.0.0.1:18360" ] in
  let req_ok =
    Http.Request.make_test ~sw
      ~headers:[ ("Origin", "http://127.0.0.1:18360"); ("X-CSRF-Token", tok_str) ]
      PATCH "/posts/1"
  in
  Alcotest.(check bool) "valid CSRF passes" true
    (Result.is_ok (Csrf.verify ~allowed_origins:allowed ~session ~form_token:None req_ok));
  let req_xsrf =
    Http.Request.make_test ~sw
      ~headers:[ ("Origin", "http://127.0.0.1:18360"); ("X-XSRF-TOKEN", Uri.pct_encode tok_str) ]
      PATCH "/posts/1"
  in
  Alcotest.(check bool) "valid X-XSRF-TOKEN passes" true
    (Result.is_ok (Csrf.verify ~allowed_origins:allowed ~session ~form_token:None req_xsrf));
  let req_bad_tok =
    Http.Request.make_test ~sw
      ~headers:[ ("Origin", "http://127.0.0.1:18360"); ("X-CSRF-Token", "tampered") ]
      PATCH "/posts/1"
  in
  Alcotest.(check bool) "tampered CSRF rejected" true
    (Csrf.verify ~allowed_origins:allowed ~session ~form_token:None req_bad_tok
     = Error `Invalid_token);
  let req_bad_origin =
    Http.Request.make_test ~sw
      ~headers:[ ("Origin", "https://evil.example"); ("X-CSRF-Token", tok_str) ]
      PATCH "/posts/1"
  in
  Alcotest.(check bool) "Origin mismatch rejected" true
    (Csrf.verify ~allowed_origins:allowed ~session ~form_token:None req_bad_origin
     = Error `Origin_mismatch);
  let req_missing =
    Http.Request.make_test ~sw ~headers:[ ("Origin", "http://127.0.0.1:18360") ] PATCH "/posts/1"
  in
  Alcotest.(check bool) "missing CSRF rejected" true
    (Csrf.verify ~allowed_origins:allowed ~session ~form_token:None req_missing
     = Error `Missing_token)

let test_db_session_and_vertical_slice () =
  let db_url =
    match Sys.getenv_opt "DATABASE_URL" with
    | Some u when String.length (String.trim u) > 0 -> String.trim u
    | _ -> "sqlite3:///tmp/laravel_ml_http_test.sqlite3"
  in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let cfg = App.Config.make_test ~database_url:db_url () in
  App.Application.with_env ~sw ~stdenv ~config:cfg (fun env ->
    (match Db.Pool.dialect env.db with
     | Db.Postgres -> ()
     | Db.Sqlite ->
         let ddl sql =
           Db.query_exec env.db
             Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ sql)
             ()
         in
         ddl
           "CREATE TABLE IF NOT EXISTS users (id TEXT PRIMARY KEY, email TEXT NOT NULL UNIQUE, \
            password_hash TEXT NOT NULL, email_verified_at TEXT, \
            created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))";
         ddl
           "CREATE TABLE IF NOT EXISTS sessions (id TEXT PRIMARY KEY, user_id TEXT REFERENCES \
            users(id) ON DELETE CASCADE, csrf_secret TEXT NOT NULL, payload TEXT NOT NULL DEFAULT \
            '{}', last_active_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')), \
            expires_at TEXT NOT NULL)";
         ddl
           "CREATE TABLE IF NOT EXISTS posts (id TEXT PRIMARY KEY, team_slug TEXT NOT NULL, \
            author_id TEXT NOT NULL REFERENCES users(id), slug TEXT NOT NULL, title TEXT NOT \
            NULL, subtitle TEXT, body TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'draft', \
            version INTEGER NOT NULL DEFAULT 1, published_at TEXT, created_at TEXT NOT NULL \
            DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')), updated_at TEXT NOT NULL DEFAULT \
            (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')), CONSTRAINT posts_team_slug_key UNIQUE \
            (team_slug, slug))";
         ddl
           "CREATE TABLE IF NOT EXISTS jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, queue TEXT NOT \
            NULL, job_name TEXT NOT NULL, payload_version INTEGER NOT NULL DEFAULT 1, payload \
            TEXT NOT NULL, attempts INTEGER NOT NULL DEFAULT 0, max_attempts INTEGER NOT NULL \
            DEFAULT 5, available_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')), \
            leased_until TEXT, leased_by TEXT, created_at TEXT NOT NULL DEFAULT \
            (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))");
    let uid = ok_exn (Shared.Ids.User_id.of_string "01950000-0000-7000-8000-000000000101") in
    let pid = ok_exn (Shared.Ids.Post_id.of_string "01950000-0000-7000-8000-000000000201") in
    let team = ok_exn (Shared.Ids.Team_slug.of_string "acme") in
    (* Reset test rows cleanly *)
    let cleanup_jobs =
      Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM jobs")
    in
    let cleanup_posts =
      Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM posts")
    in
    let cleanup_sessions =
      Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM sessions")
    in
    let cleanup_users =
      Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM users")
    in
    let count_jobs_req =
      Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64 @@ "SELECT count(*) FROM jobs")
    in
    let find_session_id_req =
      Caqti_request.Infix.(
        Caqti_type.string ->? Caqti_type.string @@ "SELECT id FROM sessions WHERE id = ?")
    in
    Db.query_exec env.db cleanup_jobs ();
    Db.query_exec env.db cleanup_posts ();
    Db.query_exec env.db cleanup_sessions ();
    Db.query_exec env.db cleanup_users ();
    let seed_res =
      Db.transaction env.db (fun tx ->
        App.Models.Accounts.create_user tx ~id:uid ~email:"ada@example.com"
          ~password_hash:"argon2id$test"
          ~email_verified_at:(Some "2026-12-05T10:00:00Z");
        App.Models.Publishing.create_post_tx tx ~id:pid ~team_slug:team ~author_id:uid
          ~slug:"hello-ocaml" ~title:"Hello OCaml" ~subtitle:(Some "Keep me")
          ~body:"Direct style over Eio." ~status:"published"
          ~published_at:(Some "2026-12-05T10:00:00Z");
        Ok ())
    in
    Alcotest.(check bool) "seed ok" true (Result.is_ok seed_res);
    (* Verify DB session stores SHA-256 hash, never raw token *)
    let session, raw_tok = Session.Store.load_or_create env.sessions ~cookie_token:None in
    let principal : Session.Principal.t =
      { user_id = uid; email = "ada@example.com"; email_verified_at = Some "2026-12-05T10:00:00Z" }
    in
    Session.set_principal session (Some principal);
    Session.Store.persist env.sessions session ~raw_token:raw_tok;
    let hashed = Session.sha256_token raw_tok in
    Alcotest.(check (option string)) "raw token not in sessions.id" None
      (Db.query_find_opt env.db find_session_id_req raw_tok);
    Alcotest.(check (option string)) "sha256 hash stored in sessions.id" (Some hashed)
      (Db.query_find_opt env.db find_session_id_req hashed);
    (* Reload session from DB *)
    let reloaded, _ = Session.Store.load_or_create env.sessions ~cookie_token:(Some raw_tok) in
    Alcotest.(check (option string)) "reloaded principal email" (Some "ada@example.com")
      (Option.map (fun (p : Session.Principal.t) -> p.email) (Session.principal reloaded));
    (* Vertical-slice PATCH with Keep subtitle + Set title *)
    let handler = App.Application.make_handler env in
    let csrf_tok = Csrf.token_to_string (Csrf.token reloaded) in
    let cookie_val = Printf.sprintf "%s=%s" Session.cookie_name raw_tok in
    let patch_url = Shared.Route.url Shared.Web_paths.posts_update pid in
    let edit_url = Shared.Route.url Shared.Web_paths.posts_edit pid in
    let req_keep =
      Http.Request.make_test ~sw
        ~headers:
          [
            ("Cookie", cookie_val);
            ("X-CSRF-Token", csrf_tok);
            ("X-Inertia", "true");
            ("Content-Type", "application/json");
          ]
        ~body:{|{"title":"Updated Title","version":1}|}
        PATCH patch_url
    in
    let resp_keep = handler req_keep in
    Alcotest.(check int) "PATCH coerces to 303" 303 resp_keep.status;
    let after_keep = Option.get (App.Models.Publishing.find_post env.db pid) in
    Alcotest.(check string) "title updated" "Updated Title"
      (App.Domain.Posts.Post_title.to_string after_keep.title);
    Alcotest.(check (option string)) "subtitle kept intact" (Some "Keep me")
      (Option.map App.Domain.Posts.Post_subtitle.to_string after_keep.subtitle);
    Alcotest.(check int32) "version incremented" 2l
      (Shared.Ids.Int32_count.to_int32 after_keep.version);
    (* Check atomic job enqueue *)
    let jobs_n =
      Db.transaction env.db (fun tx -> Ok (Db.find tx count_jobs_req ()))
      |> Result.get_ok
    in
    Alcotest.(check int64) "Notify_post_published enqueued atomically" 1L jobs_n;
    (* Follow-up GET /posts/:id/edit pops top-level flash *)
    let req_edit =
      Http.Request.make_test ~sw
        ~headers:[ ("Cookie", cookie_val); ("X-Inertia", "true") ]
        GET edit_url
    in
    let resp_edit = handler req_edit in
    Alcotest.(check int) "edit XHR 200" 200 resp_edit.status;
    Alcotest.(check (option string)) "X-Inertia header" (Some "true")
      (Http.Headers.get resp_edit.headers "X-Inertia");
    (match resp_edit.body with
     | Http.Body.String body ->
         let j = Yojson.Safe.from_string body in
         let flash_msg = Yojson.Safe.Util.(member "flash" j |> member "success" |> to_string) in
         Alcotest.(check string) "top-level flash" "Post updated." flash_msg;
         let big = Yojson.Safe.Util.(member "bigIntegers" j |> to_bool) in
         Alcotest.(check bool) "bigIntegers true" true big;
         let preserve_big = Yojson.Safe.Util.(member "preserveBigIntegers" j |> to_bool) in
         Alcotest.(check bool) "preserveBigIntegers true" true preserve_big;
         let shared_props =
           Yojson.Safe.Util.(member "sharedProps" j |> to_list |> List.map to_string)
         in
         Alcotest.(check bool) "flash excluded from sharedProps" false
           (List.mem "flash" shared_props);
         Alcotest.(check bool) "auth in sharedProps" true (List.mem "auth" shared_props);
         Alcotest.(check bool) "errors in sharedProps" true (List.mem "errors" shared_props)
     | _ -> Alcotest.fail "Expected string JSON body");
    (* PATCH with Clear subtitle *)
    let req_clear =
      Http.Request.make_test ~sw
        ~headers:
          [
            ("Cookie", cookie_val);
            ("X-CSRF-Token", csrf_tok);
            ("X-Inertia", "true");
            ("Content-Type", "application/json");
          ]
        ~body:{|{"subtitle":null,"version":2}|}
        PATCH patch_url
    in
    let resp_clear = handler req_clear in
    Alcotest.(check int) "Clear PATCH 303" 303 resp_clear.status;
    let after_clear = Option.get (App.Models.Publishing.find_post env.db pid) in
    Alcotest.(check (option string)) "subtitle cleared to NULL" None
      (Option.map App.Domain.Posts.Post_subtitle.to_string after_clear.subtitle);
    (* PATCH with empty title -> 303 + error bag *)
    let req_invalid =
      Http.Request.make_test ~sw
        ~headers:
          [
            ("Cookie", cookie_val);
            ("X-CSRF-Token", csrf_tok);
            ("X-Inertia", "true");
            ("X-Inertia-Error-Bag", "postEdit");
            ("Content-Type", "application/json");
          ]
        ~body:{|{"title":"","version":3}|}
        PATCH patch_url
    in
    let resp_inv = handler req_invalid in
    Alcotest.(check int) "Invalid PATCH 303" 303 resp_inv.status;
    let resp_after_inv = handler req_edit in
    (match resp_after_inv.body with
     | Http.Body.String body ->
         let j = Yojson.Safe.from_string body in
         let err_title =
           Yojson.Safe.Util.(
             member "props" j |> member "errors" |> member "postEdit" |> member "title"
             |> to_string)
         in
         Alcotest.(check bool) "postEdit title error populated" true (String.length err_title > 0)
     | _ -> Alcotest.fail "Expected string JSON body"))

let test_contract_gen_determinism_and_drift () =
  let tmp_dir = Printf.sprintf "/tmp/contract-gen-test-%d" (Unix.getpid ()) in
  let contracts =
    [
      Contract_ts.Registered Shared.Posts_contract.post_status_dto;
      Contract_ts.Registered Shared.Posts_contract.post_dto;
      Contract_ts.Registered Shared.Posts_contract.posts_index_props;
      Contract_ts.Registered Shared.Posts_contract.posts_edit_props;
      Contract_ts.Registered Shared.Posts_contract.update_post_input;
    ]
  in
  let routes = Shared.Web_paths.all_meta @ Shared.Api_paths.all_meta in
  let m1 =
    match Contract_ts.generate ~output_dir:tmp_dir ~check:false ~contracts ~routes with
    | Ok m -> m
    | Error _ -> Alcotest.fail "generate failed"
  in
  let m2 =
    match Contract_ts.generate ~output_dir:tmp_dir ~check:true ~contracts ~routes with
    | Ok m -> m
    | Error _ -> Alcotest.fail "check failed immediately after generate"
  in
  Alcotest.(check bool) "deterministic hashes" true (m1.files = m2.files);
  (* Mutate types.ts and assert drift detection *)
  let oc = open_out (Filename.concat tmp_dir "types.ts") in
  output_string oc "// drifted\n";
  close_out oc;
  (match Contract_ts.generate ~output_dir:tmp_dir ~check:true ~contracts ~routes with
   | Error (`Drift files) ->
       Alcotest.(check bool) "types.ts flagged as drifted" true (List.mem "types.ts" files)
   | _ -> Alcotest.fail "Expected drift error");
  ignore (Sys.command ("rm -rf " ^ Filename.quote tmp_dir))

let () =
  Alcotest.run "http_and_contracts"
    [
      ( "qcheck2_properties",
        [
          Alcotest.test_case "patch 3-state roundtrip (500)" `Quick test_qcheck_patch_roundtrip;
          Alcotest.test_case "variant tagged roundtrip (500)" `Quick test_qcheck_variant_roundtrip;
          Alcotest.test_case "branded ids roundtrip (500)" `Quick test_qcheck_branded_ids;
          Alcotest.test_case "int32_count and int64_bigint (500)" `Quick
            test_qcheck_int32_and_bigint;
          Alcotest.test_case "iso_date and rfc3339_utc (500)" `Quick test_qcheck_dates_and_times;
          Alcotest.test_case "route url/match_path roundtrip (500)" `Quick
            test_qcheck_route_roundtrip;
          Alcotest.test_case "escape_json_for_script XSS safety (500)" `Quick
            test_qcheck_escape_json_for_script;
        ] );
      ( "http_session_csrf_inertia",
        [
          Alcotest.test_case "access-indexed GADT router" `Quick test_access_indexed_router;
          Alcotest.test_case "Inertia v3 redirects, 409, Vary" `Quick test_inertia_protocol_rules;
          Alcotest.test_case "session cookie flags and CSRF eqaf/origin" `Quick
            test_csrf_and_session_flags;
          Alcotest.test_case "DB session SHA-256 + vertical-slice PATCH/Jobs" `Quick
            test_db_session_and_vertical_slice;
          Alcotest.test_case "contract-gen determinism and drift check" `Quick
            test_contract_gen_determinism_and_drift;
        ] );
    ]
