type db_profile = Sqlite | Postgres

type options = {
  target_dir : string;
  package_name : string option;
  db : db_profile;
  melange : bool;
  react : bool;
  minimal : bool;
  framework_path : string option;
  force : bool;
  json : bool;
}

let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "asr";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "land";
    "lazy";
    "let";
    "lor";
    "lsl";
    "lsr";
    "lxor";
    "match";
    "method";
    "mod";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

let validate_package_slug raw =
  let slug = String.trim raw in
  let len = String.length slug in
  if len < 2 || len > 63 then
    Error
      (Printf.sprintf
         "Package name %S must be between 2 and 63 characters (got %d)." slug
         len)
  else if not (slug.[0] >= 'a' && slug.[0] <= 'z') then
    Error
      (Printf.sprintf
         "Package name %S must begin with a lowercase ASCII letter." slug)
  else if slug.[len - 1] = '-' then
    Error (Printf.sprintf "Package name %S must not end with '-'." slug)
  else
    let ok_chars = ref true in
    for i = 0 to len - 1 do
      match slug.[i] with
      | 'a' .. 'z' | '0' .. '9' | '-' -> ()
      | _ -> ok_chars := false
    done;
    if not !ok_chars then
      Error
        (Printf.sprintf
           "Package name %S may only contain lowercase letters, digits, and \
            hyphens."
           slug)
    else if String.starts_with ~prefix:"camavel" slug then
      Error
        (Printf.sprintf
           "Package name %S is reserved (cannot start with 'camavel')." slug)
    else
      let snake = String.map (fun c -> if c = '-' then '_' else c) slug in
      if List.mem snake ocaml_keywords then
        Error
          (Printf.sprintf
             "Package name %S collides with an OCaml reserved keyword." slug)
      else Ok slug

let derive_package_slug dir_path =
  let trimmed = String.trim dir_path in
  let no_trailing =
    let len = String.length trimmed in
    let rec strip i =
      if i > 1 && trimmed.[i - 1] = '/' then strip (i - 1) else i
    in
    String.sub trimmed 0 (strip len)
  in
  let base = Filename.basename no_trailing in
  let buf = Buffer.create (String.length base) in
  let prev_dash = ref false in
  String.iter
    (fun c ->
      let lc = Char.lowercase_ascii c in
      if (lc >= 'a' && lc <= 'z') || (lc >= '0' && lc <= '9') then (
        Buffer.add_char buf lc;
        prev_dash := false)
      else if (c = '-' || c = '_' || c = ' ') && not !prev_dash then (
        if Buffer.length buf > 0 then Buffer.add_char buf '-';
        prev_dash := true))
    base;
  let candidate =
    let s = Buffer.contents buf in
    let len = String.length s in
    if len > 0 && s.[len - 1] = '-' then String.sub s 0 (len - 1) else s
  in
  validate_package_slug candidate

let replace_all ~pattern ~replacement text =
  let plen = String.length pattern in
  let tlen = String.length text in
  if plen = 0 then text
  else
    let buf = Buffer.create tlen in
    let rec loop i =
      if i + plen > tlen then Buffer.add_substring buf text i (tlen - i)
      else if String.sub text i plen = pattern then (
        Buffer.add_string buf replacement;
        loop (i + plen))
      else (
        Buffer.add_char buf text.[i];
        loop (i + 1))
    in
    loop 0;
    Buffer.contents buf

let minimal_migration_path rel =
  let directory = "database/migrations/" in
  if not (String.starts_with ~prefix:directory rel) then Some rel
  else
    let basename =
      String.sub rel (String.length directory)
        (String.length rel - String.length directory)
    in
    let remap from_ to_ =
      if String.starts_with ~prefix:from_ basename then
        let plen = String.length from_ in
        Some (to_ ^ String.sub basename plen (String.length basename - plen))
      else None
    in
    let mapped =
      if String.starts_with ~prefix:"0001_" basename then Some basename
      else
        match remap "0003_create_jobs" "0002_create_jobs" with
        | Some _ as mapped -> mapped
        | None -> (
            match
              remap "0005_create_password_resets_and_auth_throttles"
                "0003_create_password_resets_and_auth_throttles"
            with
            | Some _ as mapped -> mapped
            | None -> (
                match
                  remap "0007_create_mail_outbox_audit"
                    "0004_create_mail_outbox_audit"
                with
                | Some _ as mapped -> mapped
                | None ->
                    remap "0008_create_cache_and_scheduler_locks"
                      "0005_create_cache_and_scheduler_locks"))
    in
    Option.map (Filename.concat directory) mapped

let minimal_excluded_path rel =
  let stems =
    [
      "app/chaos_probes.";
      "app/domain/posts.";
      "app/domain/team_slug.";
      "app/http/controllers/posts.";
      "app/http/controllers/post_attachments.";
      "app/http/controllers/billing.";
      "app/http/requests/store_post.";
      "app/http/requests/update_post.";
      "app/http/requests/upload_attachment.";
      "app/jobs/notify_post_published.";
      "app/mail/post_published_mail.";
      "app/models/publishing.";
      "app/models/attachments.";
      "app/views/posts_html.";
      "app/views/billing_html.";
      "bin/conformance_server.";
      "shared/posts_contract.";
      "shared/billing_contract.";
      "resources/js/components/AttachmentPanel.";
      "resources/js/lib/usePatchForm.test.";
      "resources/js/generated/types.";
      "resources/js/generated/routes.";
      "resources/js/generated/scalars.";
      "resources/js/generated/manifest.";
      "frontend/components/Attachment_panel.";
    ]
  in
  let prefixes =
    [
      ".agents/";
      "test/";
      "app/policies/";
      "app/seeders/";
      "app/services/";
      "resources/js/pages/Posts/";
      "resources/js/pages/Settings/";
      "frontend/pages/Posts/";
      "frontend/pages/Settings/";
    ]
  in
  List.exists (fun prefix -> String.starts_with ~prefix rel) stems
  || List.exists (fun prefix -> String.starts_with ~prefix rel) prefixes

let minimal_overlay_entries ~melange ~react =
  let profile =
    if melange then "melange/" else if react then "react/" else "vue/"
  in
  List.filter_map
    (fun (entry : Starter_minimal_bundle.file_entry) ->
      let rel = entry.rel_path in
      if String.starts_with ~prefix:"common/" rel then
        Some (String.sub rel 7 (String.length rel - 7), entry.contents)
      else if String.starts_with ~prefix:profile rel then
        let plen = String.length profile in
        Some (String.sub rel plen (String.length rel - plen), entry.contents)
      else None)
    Starter_minimal_bundle.files

let rewrite_minimal_application contents =
  let shared_props_before =
    {|let shared_props_resolver _req session =
  let user_json =
    match Http_lib.Session.principal session with
    | None -> `Null
    | Some p ->
        `Assoc
          [
            ("id", `String (Camavel_shared.Ids.User_id.to_string p.user_id));
            ("email", `String p.email);
            ( "email_verified_at",
              match p.email_verified_at with
              | Some ts -> `String ts
              | None -> `Null );
          ]
  in
  [ ("auth", `Assoc [ ("user", user_json) ]) ]
|}
  in
  let shared_props_after =
    {|let negotiated_locale req =
  Http_lib.Accept_language.negotiate
    (Http_lib.Request.header req "Accept-Language")

let locale_language_tag locale =
  String.map (fun c -> if c = '_' then '-' else c) locale

let default_lang_resolver req _session =
  locale_language_tag (negotiated_locale req)

let catalog_cache : (string, Yojson.Safe.t) Hashtbl.t = Hashtbl.create 3

let load_catalog ~(env : Camavel.Env.t) locale =
  let lang_dir =
    Filename.concat (Filename.dirname env.config.public_dir) "lang"
  in
  let path = Filename.concat lang_dir (locale ^ ".json") in
  try
    match
      Yojson.Safe.from_string (In_channel.with_open_bin path In_channel.input_all)
    with
    | `Assoc _ as catalog -> catalog
    | _ -> `Assoc []
  with _ -> `Assoc []

let read_catalog ~env locale =
  match Hashtbl.find_opt catalog_cache locale with
  | Some catalog -> catalog
  | None ->
      let catalog = load_catalog ~env locale in
      Hashtbl.replace catalog_cache locale catalog;
      catalog

let shared_props_resolver ~(env : Camavel.Env.t) req session =
  let user_json =
    match Http_lib.Session.principal session with
    | None -> `Null
    | Some p ->
        `Assoc
          [
            ("id", `String (Camavel_shared.Ids.User_id.to_string p.user_id));
            ("email", `String p.email);
            ( "email_verified_at",
              match p.email_verified_at with
              | Some ts -> `String ts
              | None -> `Null );
          ]
  in
  let locale = negotiated_locale req in
  [
    ("auth", `Assoc [ ("user", user_json) ]);
    ("locale", `String locale);
    ("translations", read_catalog ~env locale);
  ]
|}
  in
  let team_block =
    {|  let team_slug =
    match Starter_shared.Ids.Team_slug.of_string default_team_slug with
    | Ok s -> s
    | Error msg -> failwith ("Invalid default_team_slug: " ^ msg)
  in
|}
  in
  let chaos_block =
    {|  let chaos_enabled = Chaos_probes.is_enabled Sys.getenv_opt in
  let static_or_sessioned req =
    match Chaos_probes.maybe_handle_http ~enabled:chaos_enabled ~env req with
    | Some chaos_resp -> chaos_resp
    | None -> (
        match try_serve_static req with
        | Some static_resp -> static_resp
        | None -> sessioned_handler req)
|}
  in
  let sanctum_reset_hook =
    {|      ~on_password_reset:(fun tx ~user_id ->
        let now =
          Option.value ~default:Ptime.epoch
            (Ptime.of_float_s (Eio.Time.now env.clock))
        in
        Camavel_sanctum.Store.revoke_for_password_reset tx ~now ~user_id)
|}
  in
  contents
  |> replace_all ~pattern:shared_props_before ~replacement:shared_props_after
  |> replace_all
       ~pattern:
         "    ?(default_team_slug = \"acme\") ?(posts_per_page = 20) \
          ?password_cost"
       ~replacement:"    ?password_cost"
  |> replace_all ~pattern:team_block ~replacement:""
  |> replace_all
       ~pattern:
         ("      ?password_cost ?throttle_policy\n" ^ sanctum_reset_hook
        ^ "      ()")
       ~replacement:"      ?password_cost ?throttle_policy ()"
  |> replace_all
       ~pattern:
         "      default_team_slug = team_slug;\n\
         \      posts_per_page = max 1 posts_per_page;\n"
       ~replacement:""
  |> replace_all
       ~pattern:"    ?api_rate_limits ?billing (env : Camavel.Env.t) :"
       ~replacement:"    ?api_rate_limits (env : Camavel.Env.t) :"
  |> replace_all ~pattern:"      billing;\n" ~replacement:""
  |> replace_all ~pattern:"      ~shared_props:shared_props_resolver assets"
       ~replacement:
         "      ~shared_props:(shared_props_resolver ~env)\n\
         \      ~default_lang:default_lang_resolver assets"
  |> replace_all ~pattern:chaos_block
       ~replacement:
         {|  let static_or_sessioned req =
    match try_serve_static req with
    | Some static_resp -> static_resp
    | None -> sessioned_handler req
|}
  |> replace_all ~pattern:"Http.Controllers.Posts.dev_revision"
       ~replacement:"\"minimal\""
  |> replace_all
       ~pattern:
         "    Http_lib.Security.Headers_policy.apply headers_policy req resp"
       ~replacement:
         "    Http_lib.Security.Headers_policy.apply headers_policy req resp\n\
         \    |> Http_lib.Response.add_vary \"Accept-Language\""

let rewrite_minimal_entry ~rel_path contents =
  let c =
    contents
    |> replace_all ~pattern:"Web_paths.html_posts_index"
         ~replacement:"Web_paths.home"
    |> replace_all ~pattern:"Web_paths.posts_index"
         ~replacement:"Web_paths.home"
    |> replace_all ~pattern:"routes.postsIndex()" ~replacement:"routes.home()"
    |> replace_all ~pattern:"cm-post-meta" ~replacement:"cm-meta"
    |> replace_all ~pattern:"cm-post-list" ~replacement:"cm-list"
    |> replace_all ~pattern:"cm-post-item" ~replacement:"cm-list-item"
    |> replace_all ~pattern:"Camavel Publishing" ~replacement:"Camavel"
    |> replace_all
         ~pattern:
           "Starter_shared.Posts_contract.all @ Starter_shared.Auth_contract.all\n\
           \  @ Starter_shared.Billing_contract.all"
         ~replacement:
           "Starter_shared.Home_contract.all @ Starter_shared.Auth_contract.all"
    |> replace_all
         ~pattern:
           "Starter_shared.Posts_contract.all\n\
           \  @ Starter_shared.Auth_contract.all\n\
           \  @ Starter_shared.Billing_contract.all"
         ~replacement:
           "Starter_shared.Home_contract.all @ Starter_shared.Auth_contract.all"
    |> replace_all
         ~pattern:
           "Starter_shared.Posts_contract.all @ \
            Starter_shared.Auth_contract.all"
         ~replacement:
           "Starter_shared.Home_contract.all @ Starter_shared.Auth_contract.all"
    |> replace_all ~pattern:"  ?billing:Camavel_facture.Stripe.service ->\n"
         ~replacement:""
    |> replace_all ~pattern:"~default_team_slug:starter_cfg.default_team_slug"
         ~replacement:""
    |> replace_all ~pattern:"~posts_per_page:starter_cfg.posts_per_page env"
         ~replacement:"env"
    |> replace_all ~pattern:"?default_team_slug:string ->" ~replacement:""
    |> replace_all ~pattern:"?posts_per_page:int ->" ~replacement:""
    |> replace_all ~pattern:"and publishing posts right away."
         ~replacement:"and building your application right away."
  in
  let c =
    if String.equal rel_path "app/application.ml" then
      rewrite_minimal_application c
    else if String.equal rel_path "app/dune" then
      c
      |> replace_all ~pattern:"  camavel_sanctum\n" ~replacement:""
      |> replace_all ~pattern:"  camavel_facture\n" ~replacement:""
    else c
  in
  let c =
    if String.equal rel_path "Dockerfile" then
      replace_all c
        ~pattern:
          "COPY --chown=root:root database/migrations \
           /srv/camavel/database/migrations"
        ~replacement:
          "COPY --chown=root:root lang /srv/camavel/lang\n\
           COPY --chown=root:root database/migrations \
           /srv/camavel/database/migrations"
    else c
  in
  if String.equal rel_path "package.json" then
    c
    |> replace_all
         ~pattern:
           ",\n\
           \    \"test:unit\": \"node --experimental-strip-types --test \
            resources/js/lib/usePatchForm.test.ts\""
         ~replacement:""
  else c

let rec mkdir_p mode path =
  if String.equal path "" || String.equal path "." || String.equal path "/" then
    ()
  else if Sys.file_exists path then ()
  else (
    mkdir_p mode (Filename.dirname path);
    try Unix.mkdir path mode with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let write_file path contents =
  mkdir_p 0o755 (Filename.dirname path);
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc contents)

(** Creates [path] with mode [0600]. Returns [false] and leaves the file alone
    when it already exists. *)
let create_private_file path contents =
  mkdir_p 0o755 (Filename.dirname path);
  match
    Unix.openfile path
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ]
      0o600
  with
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> false
  | fd ->
      let oc = Unix.out_channel_of_descr fd in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () ->
          output_string oc contents;
          close_out oc);
      true

let rng_initialized = Atomic.make false

let generate_app_key_hex () =
  if not (Atomic.get rng_initialized) then
    if Atomic.compare_and_set rng_initialized false true then
      Mirage_crypto_rng_unix.use_default ();
  let bytes = Mirage_crypto_rng.generate 32 in
  let buf = Buffer.create 64 in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    bytes;
  Buffer.contents buf

let strip_package_deps_matching ~predicate content =
  let lines = String.split_on_char '\n' content in
  let count_char s ch =
    let n = ref 0 in
    String.iter (fun c -> if c = ch then incr n) s;
    !n
  in
  let stripped =
    List.filter_map
      (fun line ->
        let t = String.trim line in
        if predicate t then
          let opens = count_char t '(' in
          let closes = count_char t ')' in
          let extra_closes = closes - opens in
          if extra_closes > 0 then Some (" " ^ String.make extra_closes ')')
          else None
        else Some line)
      lines
  in
  let rec drop_empty_deps = function
    | [] -> []
    | a :: b :: rest when String.trim a = "(deps" ->
        let tb = String.trim b in
        if tb = ")" then drop_empty_deps rest
        else if String.length tb > 1 && String.for_all (fun c -> c = ')') tb
        then
          (" " ^ String.sub tb 1 (String.length tb - 1)) :: drop_empty_deps rest
        else a :: drop_empty_deps (b :: rest)
    | x :: rest -> x :: drop_empty_deps rest
  in
  String.concat "\n" (drop_empty_deps stripped)

let strip_monorepo_package_deps_in_dune content =
  strip_package_deps_matching
    ~predicate:(fun t -> String.starts_with ~prefix:"(package camavel" t)
    content

let strip_cli_package_dep_in_dune content =
  strip_package_deps_matching
    ~predicate:(fun t -> String.starts_with ~prefix:"(package camavel_cli" t)
    content

let rewrite_entry ~pkg_slug ~snake ~pascal ~vendored ~melange ~react ~rel_path
    ~contents =
  let rel = rel_path in
  let is_text_rewrite =
    Filename.check_suffix rel ".ml"
    || Filename.check_suffix rel ".mli"
    || Filename.check_suffix rel ".mlx"
    || Filename.check_suffix rel ".ts"
    || Filename.check_suffix rel ".tsx"
    || Filename.check_suffix rel ".t"
    || Filename.check_suffix rel ".md"
    || Filename.check_suffix rel ".json"
    || Filename.check_suffix rel ".js"
    || Filename.check_suffix rel ".yaml"
    || Filename.basename rel = "dune"
  in
  if not is_text_rewrite then contents
  else
    let c =
      contents
      |> replace_all ~pattern:"starter_shared" ~replacement:(snake ^ "_shared")
      |> replace_all ~pattern:"Starter_shared" ~replacement:(pascal ^ "_shared")
      |> replace_all ~pattern:"starter_app" ~replacement:(snake ^ "_app")
      |> replace_all ~pattern:"Starter_app" ~replacement:(pascal ^ "_app")
      |> replace_all ~pattern:"starter_melange_ui" ~replacement:(snake ^ "_ui")
      |> replace_all ~pattern:"Starter_melange_ui" ~replacement:(pascal ^ "_ui")
      |> replace_all ~pattern:"starter_test_support"
           ~replacement:(snake ^ "_test_support")
      |> replace_all ~pattern:"Starter_test_support"
           ~replacement:(pascal ^ "_test_support")
      |> replace_all ~pattern:"camavel-starter-melange" ~replacement:pkg_slug
      |> replace_all ~pattern:"camavel-starter-react" ~replacement:pkg_slug
      |> replace_all ~pattern:"camavel-starter" ~replacement:pkg_slug
      |> replace_all ~pattern:"name: camavel-prod"
           ~replacement:("name: " ^ pkg_slug ^ "-prod")
    in
    let c =
      if String.equal rel "bin/main.ml" then
        c
        |> replace_all ~pattern:"\"starter-react/resources/js/generated\""
             ~replacement:"\"resources/js/generated\""
        |> replace_all ~pattern:"\"starter/resources/js/generated\""
             ~replacement:"\"resources/js/generated\""
        |> replace_all ~pattern:"\"starter/test/fixtures/contracts\""
             ~replacement:"\"test/fixtures/contracts\""
      else c
    in
    let c =
      if melange && String.equal rel "resources/js/app.js" then
        replace_all
          ~pattern:
            "../../../_build/default/starter-melange/frontend/output/starter-melange/frontend/app.js"
          ~replacement:"../../_build/default/frontend/output/frontend/app.js" c
      else if melange && String.equal rel "vite.config.js" then
        replace_all
          ~pattern:"\"../_build/default/starter-melange/frontend/output\""
          ~replacement:"\"_build/default/frontend/output\"" c
      else if melange && String.equal rel "app/application.ml" then
        c
        |> replace_all ~pattern:"Inertia.Vite.resolve ?entry_key"
             ~replacement:
               "Inertia.Vite.resolve ~entry_key:(Option.value \
                ~default:\"resources/js/app.js\" entry_key)"
      else if react && String.equal rel "app/application.ml" then
        c
        |> replace_all ~pattern:"Inertia.Vite.resolve ?entry_key"
             ~replacement:
               "Inertia.Vite.resolve ~entry_key:(Option.value \
                ~default:\"resources/js/app.tsx\" entry_key)"
      else c
    in
    let c =
      if String.equal (Filename.basename rel) "dune" then
        if vendored then strip_cli_package_dep_in_dune c
        else strip_monorepo_package_deps_in_dune c
      else c
    in
    c

let starter_addons ~minimal =
  if minimal then [] else [ "camavel_sanctum"; "camavel_facture" ]

let render_dune_project ~pkg_slug ~melange ~react ~minimal =
  let addons =
    starter_addons ~minimal
    |> List.map (fun name ->
        Printf.sprintf "  (%s (and (>= 0.3.0) (< 0.4.0)))\n" name)
    |> String.concat ""
  in
  if melange then
    Printf.sprintf
      "(lang dune 3.25)\n\
       (using melange 1.0)\n\n\
       (name %s)\n\
       (version 0.1.0)\n\
       (generate_opam_files true)\n\
       (license MIT)\n\
       (authors \"%s maintainers\")\n\
       (maintainers \"maintainers@example.com\")\n\
       (homepage \"https://example.com/%s\")\n\
       (documentation \"https://example.com/%s/docs\")\n\
       (bug_reports \"https://example.com/%s/issues\")\n\
       (source (github example/%s))\n\n\
       (dialect\n\
      \ (name mlx)\n\
      \ (implementation\n\
      \  (extension mlx)\n\
      \  (merlin_reader mlx)\n\
      \  (preprocess\n\
      \   (run mlx-pp %%{input-file}))))\n\n\
       (package\n\
      \ (name %s)\n\
      \ (allow_empty)\n\
      \ (synopsis \"Camavel Melange + reason-react web application\")\n\
      \ (description \"Melange + reason-react web application built with \
       Camavel.\")\n\
      \ (depends\n\
      \  (ocaml (and (>= 5.5.0) (< 5.6.0)))\n\
      \  (dune (< 4.0))\n\
      \  (camavel (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_shared (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_db (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_migrations (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_http (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_html (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_inertia (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_inertia_melange (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (melange (and (>= 7.0.1-55) (< 7.1.0)))\n\
      \  (reason-react (and (>= 0.17.0) (< 0.18.0)))\n\
      \  (reason-react-ppx (and (>= 0.17.0) (< 0.18.0)))\n\
      \  (mlx (and (>= 0.12) (< 1.0)))\n\
       %s  (camavel_test (and :with-test (>= 0.3.0) (< 0.4.0)))\n\
      \  (odoc (and :with-doc (>= 2.4.0) (< 4.0.0)))))\n"
      pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug addons
  else if react then
    Printf.sprintf
      "(lang dune 3.25)\n\n\
       (name %s)\n\
       (version 0.1.0)\n\
       (generate_opam_files true)\n\
       (license MIT)\n\
       (authors \"%s maintainers\")\n\
       (maintainers \"maintainers@example.com\")\n\
       (homepage \"https://example.com/%s\")\n\
       (documentation \"https://example.com/%s/docs\")\n\
       (bug_reports \"https://example.com/%s/issues\")\n\
       (source (github example/%s))\n\n\
       (package\n\
      \ (name %s)\n\
      \ (allow_empty)\n\
      \ (synopsis \"Camavel TypeScript React web application\")\n\
      \ (description \"TypeScript React web application built with Camavel.\")\n\
      \ (depends\n\
      \  (ocaml (and (>= 5.5.0) (< 5.6.0)))\n\
      \  (dune (< 4.0))\n\
      \  (camavel (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_shared (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_db (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_migrations (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_http (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_html (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_inertia (and (>= 0.3.0) (< 0.4.0)))\n\
       %s  (camavel_test (and :with-test (>= 0.3.0) (< 0.4.0)))\n\
      \  (odoc (and :with-doc (>= 2.4.0) (< 4.0.0)))))\n"
      pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug addons
  else
    Printf.sprintf
      "(lang dune 3.25)\n\
       (using melange 1.0)\n\n\
       (name %s)\n\
       (version 0.1.0)\n\
       (generate_opam_files true)\n\
       (license MIT)\n\
       (authors \"%s maintainers\")\n\
       (maintainers \"maintainers@example.com\")\n\
       (homepage \"https://example.com/%s\")\n\
       (documentation \"https://example.com/%s/docs\")\n\
       (bug_reports \"https://example.com/%s/issues\")\n\
       (source (github example/%s))\n\n\
       (package\n\
      \ (name %s)\n\
      \ (allow_empty)\n\
      \ (synopsis \"Camavel web application\")\n\
      \ (description \"Standalone web application built with Camavel.\")\n\
      \ (depends\n\
      \  (ocaml (and (>= 5.5.0) (< 5.6.0)))\n\
      \  (dune (< 4.0))\n\
      \  (camavel (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_shared (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_db (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_migrations (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_http (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_html (and (>= 0.3.0) (< 0.4.0)))\n\
      \  (camavel_inertia (and (>= 0.3.0) (< 0.4.0)))\n\
       %s  (camavel_test (and :with-test (>= 0.3.0) (< 0.4.0)))\n\
      \  (melange (and :with-test (>= 7.0.1-55) (< 7.1.0)))\n\
      \  (odoc (and :with-doc (>= 2.4.0) (< 4.0.0)))))\n"
      pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug pkg_slug addons

let render_opam_file ~pkg_slug ~melange ~react ~minimal =
  let addons =
    starter_addons ~minimal
    |> List.map (fun name ->
        Printf.sprintf "  %S {>= \"0.3.0\" & < \"0.4.0\"}\n" name)
    |> String.concat ""
  in
  (* Vue apps compile the shared library to JavaScript only in tests. *)
  let test_deps =
    if melange || react then ""
    else "  \"melange\" {with-test & >= \"7.0.1-55\" & < \"7.1.0\"}\n"
  in
  let synopsis, description, extra_deps =
    if melange then
      ( "Camavel Melange + reason-react web application",
        "Melange + reason-react web application built with Camavel.",
        "  \"camavel_inertia_melange\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
        \  \"melange\" {>= \"7.0.1-55\" & < \"7.1.0\"}\n\
        \  \"reason-react\" {>= \"0.17.0\" & < \"0.18.0\"}\n\
        \  \"reason-react-ppx\" {>= \"0.17.0\" & < \"0.18.0\"}\n\
        \  \"mlx\" {>= \"0.12\" & < \"1.0\"}\n" )
    else if react then
      ( "Camavel TypeScript React web application",
        "TypeScript React web application built with Camavel.",
        "" )
    else
      ( "Camavel web application",
        "Standalone web application built with Camavel.",
        "" )
  in
  Printf.sprintf
    "# This file is generated by dune, edit dune-project instead\n\
     opam-version: \"2.0\"\n\
     version: \"0.1.0\"\n\
     synopsis: %S\n\
     description: %S\n\
     maintainer: [\"maintainers@example.com\"]\n\
     authors: [\"%s maintainers\"]\n\
     license: \"MIT\"\n\
     homepage: \"https://example.com/%s\"\n\
     doc: \"https://example.com/%s/docs\"\n\
     bug-reports: \"https://example.com/%s/issues\"\n\
     depends: [\n\
    \  \"ocaml\" {>= \"5.5.0\" & < \"5.6.0\"}\n\
    \  \"dune\" {>= \"3.25\" & < \"4.0\"}\n\
    \  \"camavel\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_shared\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_db\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_migrations\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_http\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_html\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
    \  \"camavel_inertia\" {>= \"0.3.0\" & < \"0.4.0\"}\n\
     %s  \"camavel_test\" {with-test & >= \"0.3.0\" & < \"0.4.0\"}\n\
     %s  \"odoc\" {with-doc & >= \"2.4.0\" & < \"4.0.0\"}\n\
     ]\n\
     build: [\n\
    \  [\"dune\" \"subst\"] {dev}\n\
    \  [\n\
    \    \"dune\"\n\
    \    \"build\"\n\
    \    \"-p\"\n\
    \    name\n\
    \    \"-j\"\n\
    \    jobs\n\
    \    \"@install\"\n\
    \    \"@runtest\" {with-test}\n\
    \    \"@doc\" {with-doc}\n\
    \  ]\n\
     ]\n\
     dev-repo: \"git+https://github.com/example/%s.git\"\n\
     x-maintenance-intent: [\"(latest)\"]\n"
    synopsis description pkg_slug pkg_slug pkg_slug pkg_slug
    (extra_deps ^ addons) test_deps pkg_slug

let render_root_dune ~vendored =
  let dirs_line =
    if vendored then
      "(dirs :standard \\ node_modules storage public)\n\n\
       (vendored_dirs vendor)\n\n"
    else "(dirs :standard \\ node_modules storage public)\n\n"
  in
  dirs_line
  ^ "(env\n\
    \ (dev\n\
    \  (flags\n\
    \   (:standard -w +a-4-40-41-42-44-45-48-70)))\n\
    \ (ci\n\
    \  (flags\n\
    \   (:standard\n\
    \    -w\n\
    \    +a-4-40-41-42-44-45-48-70\n\
    \    -warn-error\n\
    \    +a-4-40-41-42-44-45-48-70)))\n\
    \ (release\n\
    \  (flags\n\
    \   (:standard -w +a-4-40-41-42-44-45-48-70 -g))\n\
    \  (ocamlopt_flags\n\
    \   (:standard -O3 -g))))\n"

let render_env ~pkg_slug ~db ~app_key ~minimal =
  let db_conn, db_url =
    match db with
    | Sqlite -> ("sqlite", "sqlite3://storage/app.sqlite")
    | Postgres ->
        let db_name =
          String.map (fun c -> if c = '-' then '_' else c) pkg_slug
        in
        ( "postgres",
          Printf.sprintf "postgresql://postgres:postgres@127.0.0.1:5432/%s"
            db_name )
  in
  let demo_settings =
    if minimal then "" else "DEFAULT_TEAM_SLUG=acme\nPOSTS_PER_PAGE=20\n"
  in
  Printf.sprintf
    "APP_NAME=%s\n\
     APP_ENV=development\n\
     APP_URL=http://127.0.0.1:8000\n\
     APP_KEY=%s\n\
     HOST=127.0.0.1\n\
     PORT=8000\n\
     DB_CONNECTION=%s\n\
     DATABASE_URL=%s\n\
     %s"
    pkg_slug app_key db_conn db_url demo_settings

let render_root_gitignore () =
  "_build/\n\
   _opam/\n\
   *.install\n\
   .merlin\n\
   .env\n\
   node_modules/\n\
   public/build/\n\
   storage/*.sqlite\n\
   storage/*.sqlite-wal\n\
   storage/*.sqlite-shm\n\
   storage/dev/\n\
   vendor/\n"

let render_storage_gitignore () = "*\n!.gitignore\n"

let is_nonempty_dir path =
  if not (Sys.file_exists path) then false
  else if not (Sys.is_directory path) then true
  else Array.length (Sys.readdir path) > 0

let db_to_string = function Sqlite -> "sqlite" | Postgres -> "postgres"

let is_regular_file path =
  try Sys.file_exists path && not (Sys.is_directory path)
  with Sys_error _ -> false

let is_symlink path =
  try (Unix.lstat path).Unix.st_kind = Unix.S_LNK
  with Unix.Unix_error _ -> false

let rec rm_rf path =
  if is_symlink path then try Unix.unlink path with Unix.Unix_error _ -> ()
  else if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter
        (fun name -> rm_rf (Filename.concat path name))
        (Sys.readdir path);
      try Unix.rmdir path with Unix.Unix_error _ -> ())
    else try Unix.unlink path with Unix.Unix_error _ -> ()

let validate_framework_path ~target_dir ~framework_path =
  let raw = String.trim framework_path in
  if String.length raw = 0 then Error "Framework path must not be empty."
  else
    match
      try Ok (Unix.realpath raw) with
      | Unix.Unix_error (err, _, _) ->
          Error
            (Printf.sprintf "Framework path %S could not be resolved: %s." raw
               (Unix.error_message err))
      | Sys_error msg ->
          Error
            (Printf.sprintf "Framework path %S could not be resolved: %s." raw
               msg)
    with
    | Error _ as err -> err
    | Ok resolved_fw ->
        let dune_project = Filename.concat resolved_fw "dune-project" in
        let camavel_dune =
          Filename.concat resolved_fw "packages/camavel/dune"
        in
        if not (is_regular_file dune_project) then
          Error
            (Printf.sprintf
               "Framework path %S is missing required dune-project file."
               resolved_fw)
        else if not (is_regular_file camavel_dune) then
          Error
            (Printf.sprintf
               "Framework path %S is missing required packages/camavel/dune \
                file."
               resolved_fw)
        else
          let target_equals_fw =
            try
              String.equal (Unix.realpath (String.trim target_dir)) resolved_fw
            with Unix.Unix_error _ | Sys_error _ -> false
          in
          if target_equals_fw then
            Error
              (Printf.sprintf
                 "Target directory %S must not equal framework path %S."
                 target_dir resolved_fw)
          else Ok resolved_fw

let setup_framework_vendor ~target_dir ~framework_path =
  match validate_framework_path ~target_dir ~framework_path with
  | Error _ as err -> err
  | Ok resolved_fw -> (
      try
        let vendor_camavel =
          Filename.concat (Filename.concat target_dir "vendor") "camavel"
        in
        if is_symlink vendor_camavel || Sys.file_exists vendor_camavel then
          rm_rf vendor_camavel;
        mkdir_p 0o755 vendor_camavel;
        write_file
          (Filename.concat vendor_camavel "dune")
          "(dirs packages)\n\n\
           (subdir\n\
          \ packages\n\
          \ (dirs :standard \\ camavel_cli))\n";
        let dp_dst = Filename.concat vendor_camavel "dune-project" in
        let pkgs_dst = Filename.concat vendor_camavel "packages" in
        Unix.symlink (Filename.concat resolved_fw "dune-project") dp_dst;
        Unix.symlink (Filename.concat resolved_fw "packages") pkgs_dst;
        Ok ()
      with
      | Unix.Unix_error (err, fn, arg) ->
          Error
            (Printf.sprintf "Failed to set up vendor/camavel (%s %s: %s)." fn
               arg (Unix.error_message err))
      | Sys_error msg ->
          Error (Printf.sprintf "Failed to set up vendor/camavel: %s." msg))

let run_new (opts : options) =
  let command = "new" in
  if opts.melange && opts.react then
    let msg =
      "Flags --react and --melange are mutually exclusive; choose one frontend \
       starter."
    in
    let err_item =
      {
        Cli_json.code = "conflicting_frontend_flags";
        message = msg;
        details = None;
      }
    in
    ( Exit_code.Usage_error,
      Cli_json.error_envelope ~command ~errors:[ err_item ] (),
      [ msg ] )
  else if
    String.contains opts.target_dir '\x00' || String.trim opts.target_dir = ""
  then
    let msg = "Target directory must be a non-empty path without NUL bytes." in
    let err_item =
      { Cli_json.code = "invalid_target_dir"; message = msg; details = None }
    in
    ( Exit_code.Usage_error,
      Cli_json.error_envelope ~command ~errors:[ err_item ] (),
      [ msg ] )
  else
    let target_dir = String.trim opts.target_dir in
    let slug_res =
      match opts.package_name with
      | Some explicit -> validate_package_slug explicit
      | None -> derive_package_slug target_dir
    in
    match slug_res with
    | Error msg ->
        let err_item =
          {
            Cli_json.code = "invalid_package_name";
            message = msg;
            details = None;
          }
        in
        ( Exit_code.Usage_error,
          Cli_json.error_envelope ~command ~errors:[ err_item ] (),
          [ msg ] )
    | Ok pkg_slug -> (
        let fw_check =
          match opts.framework_path with
          | None -> Ok ()
          | Some framework_path ->
              Result.map ignore
                (validate_framework_path ~target_dir ~framework_path)
        in
        match fw_check with
        | Error msg ->
            let err_item =
              {
                Cli_json.code = "invalid_framework_path";
                message = msg;
                details = None;
              }
            in
            ( Exit_code.Usage_error,
              Cli_json.error_envelope ~command ~errors:[ err_item ] (),
              [ msg ] )
        | Ok () -> (
            if is_nonempty_dir target_dir && not opts.force then
              let msg =
                Printf.sprintf
                  "Target directory '%s' already exists and is not empty. Pass \
                   --force to scaffold into it."
                  target_dir
              in
              let err_item =
                {
                  Cli_json.code = "target_dir_not_empty";
                  message = msg;
                  details = Some (`Assoc [ ("targetDir", `String target_dir) ]);
                }
              in
              ( Exit_code.Validation_failed,
                Cli_json.error_envelope ~command ~errors:[ err_item ] (),
                [ msg ] )
            else
              let snake =
                String.map (fun c -> if c = '-' then '_' else c) pkg_slug
              in
              let pascal = String.capitalize_ascii snake in
              let vendored = Option.is_some opts.framework_path in
              mkdir_p 0o755 target_dir;
              let vendor_res =
                match opts.framework_path with
                | None -> Ok ()
                | Some framework_path ->
                    setup_framework_vendor ~target_dir ~framework_path
              in
              match vendor_res with
              | Error msg ->
                  let err_item =
                    {
                      Cli_json.code = "invalid_framework_path";
                      message = msg;
                      details = None;
                    }
                  in
                  ( Exit_code.Usage_error,
                    Cli_json.error_envelope ~command ~errors:[ err_item ] (),
                    [ msg ] )
              | Ok () ->
                  let created = ref [] in
                  let record_and_write rel contents =
                    let full = Filename.concat target_dir rel in
                    write_file full contents;
                    created := rel :: !created
                  in
                  let bundle_entries =
                    if opts.melange then
                      List.map
                        (fun (e : Starter_melange_bundle.file_entry) ->
                          (e.rel_path, e.contents))
                        Starter_melange_bundle.files
                    else if opts.react then
                      List.map
                        (fun (e : Starter_react_bundle.file_entry) ->
                          (e.rel_path, e.contents))
                        Starter_react_bundle.files
                    else
                      List.map
                        (fun (e : Starter_bundle.file_entry) ->
                          (e.rel_path, e.contents))
                        Starter_bundle.files
                  in
                  (if not opts.minimal then
                     List.iter
                       (fun (rel_path, contents) ->
                         let rewritten =
                           rewrite_entry ~pkg_slug ~snake ~pascal ~vendored
                             ~melange:opts.melange ~react:opts.react ~rel_path
                             ~contents
                         in
                         record_and_write rel_path rewritten)
                       bundle_entries
                   else
                     let overlay =
                       minimal_overlay_entries ~melange:opts.melange
                         ~react:opts.react
                     in
                     let emitted = Hashtbl.create 128 in
                     let write_minimal rel_path contents =
                       if not (Hashtbl.mem emitted rel_path) then (
                         Hashtbl.add emitted rel_path ();
                         let rewritten =
                           let contents =
                             rewrite_minimal_entry ~rel_path contents
                           in
                           rewrite_entry ~pkg_slug ~snake ~pascal ~vendored
                             ~melange:opts.melange ~react:opts.react ~rel_path
                             ~contents
                         in
                         record_and_write rel_path rewritten)
                     in
                     List.iter
                       (fun (original_rel, base_contents) ->
                         match minimal_migration_path original_rel with
                         | None -> ()
                         | Some rel_path when minimal_excluded_path rel_path ->
                             ()
                         | Some rel_path ->
                             let contents =
                               Option.value ~default:base_contents
                                 (List.assoc_opt original_rel overlay)
                             in
                             write_minimal rel_path contents)
                       bundle_entries;
                     List.iter
                       (fun (rel_path, contents) ->
                         write_minimal rel_path contents)
                       overlay);
                  record_and_write "dune-project"
                    (render_dune_project ~pkg_slug ~minimal:opts.minimal
                       ~melange:opts.melange ~react:opts.react);
                  record_and_write (pkg_slug ^ ".opam")
                    (render_opam_file ~pkg_slug ~minimal:opts.minimal
                       ~melange:opts.melange ~react:opts.react);
                  record_and_write "dune" (render_root_dune ~vendored);
                  record_and_write ".gitignore" (render_root_gitignore ());
                  record_and_write "storage/.gitignore"
                    (render_storage_gitignore ());
                  let app_key = generate_app_key_hex () in
                  record_and_write ".env.example"
                    (render_env ~pkg_slug ~db:opts.db ~minimal:opts.minimal
                       ~app_key:"replace-with-64-hex-bytes");
                  let env_created =
                    create_private_file
                      (Filename.concat target_dir ".env")
                      (render_env ~pkg_slug ~db:opts.db ~minimal:opts.minimal
                         ~app_key)
                  in
                  if env_created then created := ".env" :: !created;
                  let created_files = List.sort String.compare !created in
                  (* Normalize formatting after renaming Starter_* -> <Pascal>_* so
                     `dune build @fmt` succeeds immediately with zero diff. *)
                  let env = Native_env.subprocess_env () in
                  let ml_files =
                    List.filter_map
                      (fun rel ->
                        if
                          Filename.check_suffix rel ".ml"
                          || Filename.check_suffix rel ".mli"
                        then Some (Filename.concat target_dir rel)
                        else None)
                      created_files
                  in
                  (if ml_files <> [] then
                     try
                       let argv =
                         Array.of_list
                           ([
                              "ocamlformat";
                              "--enable-outside-detected-project";
                              "--inplace";
                            ]
                           @ ml_files)
                       in
                       let ic_out, oc_in, ic_err =
                         Unix.open_process_args_full "ocamlformat" argv env
                       in
                       close_out oc_in;
                       (try
                          while true do
                            ignore (input_line ic_out)
                          done
                        with End_of_file -> ());
                       (try
                          while true do
                            ignore (input_line ic_err)
                          done
                        with End_of_file -> ());
                       ignore (Unix.close_process_full (ic_out, oc_in, ic_err))
                     with _ -> ());
                  let dune_files =
                    List.filter_map
                      (fun rel ->
                        if Filename.basename rel = "dune" then
                          Some (Filename.concat target_dir rel)
                        else None)
                      created_files
                  in
                  List.iter
                    (fun df ->
                      try
                        let ic_out, oc_in, ic_err =
                          Unix.open_process_args_full "dune"
                            [| "dune"; "format-dune-file"; df |]
                            env
                        in
                        close_out oc_in;
                        let buf = Buffer.create 256 in
                        (try
                           while true do
                             Buffer.add_string buf (input_line ic_out);
                             Buffer.add_char buf '\n'
                           done
                         with End_of_file -> ());
                        (try
                           while true do
                             ignore (input_line ic_err)
                           done
                         with End_of_file -> ());
                        match
                          Unix.close_process_full (ic_out, oc_in, ic_err)
                        with
                        | Unix.WEXITED 0 ->
                            let formatted = Buffer.contents buf in
                            if String.length formatted > 0 then
                              write_file df formatted
                        | _ -> ()
                      with _ -> ())
                    dune_files;
                  let next_steps =
                    [
                      Printf.sprintf "cd %s" target_dir;
                      "npm install";
                      "camavel migrate";
                      "camavel dev";
                    ]
                  in
                  let frontend_str =
                    if opts.melange then "melange-react"
                    else if opts.react then "react-ts"
                    else "vue-ts"
                  in
                  let ui_lib_fields =
                    if opts.melange then
                      [ ("uiLibrary", `String (snake ^ "_ui")) ]
                    else []
                  in
                  let data =
                    `Assoc
                      ([
                         ("targetDir", `String target_dir);
                         ("packageName", `String pkg_slug);
                         ("frontend", `String frontend_str);
                         ("minimal", `Bool opts.minimal);
                         ("sharedLibrary", `String (snake ^ "_shared"));
                         ("appLibrary", `String (snake ^ "_app"));
                       ]
                      @ ui_lib_fields
                      @ [
                          ("database", `String (db_to_string opts.db));
                          ("createdCount", `Int (List.length created_files));
                          ( "createdFiles",
                            `List (List.map (fun s -> `String s) created_files)
                          );
                          ("envPreserved", `Bool (not env_created));
                          ( "nextSteps",
                            `List (List.map (fun s -> `String s) next_steps) );
                        ])
                  in
                  let envelope = Cli_json.ok_envelope ~command ~data in
                  let human =
                    [
                      Printf.sprintf
                        "Created Camavel application '%s' (%s, %s) at %s (%d \
                         files)."
                        pkg_slug frontend_str (db_to_string opts.db) target_dir
                        (List.length created_files);
                    ]
                    @ (if env_created then []
                       else [ "Kept the existing .env file unchanged." ])
                    @ [ "Next steps:" ]
                    @ List.map (fun s -> "  " ^ s) next_steps
                  in
                  (Exit_code.Ok, envelope, human)))

let subcommand : Subcommand_registry.entry =
  let name = "new" in
  let synopsis = "Scaffold a new Camavel application project." in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let target_dir_arg =
    Cmdliner.Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"DIR" ~doc:"Target directory for the new application.")
  in
  let name_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "name" ] ~docv:"SLUG"
          ~doc:"Explicit opam package slug (defaults to directory basename).")
  in
  let db_arg =
    let db_enum =
      Cmdliner.Arg.enum [ ("sqlite", Sqlite); ("postgres", Postgres) ]
    in
    Cmdliner.Arg.(
      value & opt db_enum Sqlite
      & info [ "db" ] ~docv:"DB"
          ~doc:"Default database profile: sqlite (default) or postgres.")
  in
  let melange_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "melange" ]
          ~doc:
            "Scaffold a Melange + reason-react Inertia v3 frontend instead of \
             the default Vue 3 + TypeScript frontend.")
  in
  let react_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "react" ]
          ~doc:
            "Scaffold a TypeScript React (.tsx) Inertia v3 frontend instead of \
             the default Vue 3 + TypeScript frontend.")
  in
  let minimal_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "minimal" ]
          ~doc:
            "Scaffold only framework migrations, authentication pages, and a \
             clean localized home page, without the demo blog or team \
             settings.")
  in
  let framework_path_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "framework-path" ] ~docv:"DIR"
          ~doc:
            "Optional local Camavel monorepo path to symlink under \
             vendor/camavel.")
  in
  let force_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "force" ]
          ~doc:"Allow scaffolding into an existing non-empty directory.")
  in
  let action json target_dir package_name db melange react minimal
      framework_path force =
    run_new
      {
        target_dir;
        package_name;
        db;
        melange;
        react;
        minimal;
        framework_path;
        force;
        json;
      }
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ target_dir_arg $ name_arg $ db_arg
        $ melange_flag $ react_flag $ minimal_flag $ framework_path_arg
        $ force_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
