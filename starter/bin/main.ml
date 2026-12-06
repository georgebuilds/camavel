let all_routes =
  Starter_shared.Web_paths.all_meta @ Starter_shared.Api_paths.all_meta

let all_contracts = Starter_shared.Posts_contract.all

let route_meta_to_yojson (r : Camavel_shared.Route.Meta.t) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String r.name);
      ("group", `String (Camavel_shared.Route.Group.to_string r.group));
      ("method", `String (Camavel_shared.Route.Method.to_string r.meth));
      ("access", `String r.access);
      ("pattern", `String r.pattern);
      ( "params",
        `List
          (List.map
             (fun (p : Camavel_shared.Route.Meta.param_meta) ->
               `Assoc
                 [ ("name", `String p.name); ("tsType", `String p.ts_type) ])
             r.params) );
    ]

let handle_route_list_json () =
  let doc =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("routes", `List (List.map route_meta_to_yojson all_routes));
      ]
  in
  print_endline (Yojson.Safe.to_string doc);
  exit 0

let parse_contract_gen_args argv =
  let out = ref "starter/resources/js/generated" in
  let fixtures = ref "starter/test/fixtures/contracts" in
  let check = ref false in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len do
    match argv.(!i) with
    | ("--out" | "-o") when !i + 1 < len ->
        out := argv.(!i + 1);
        i := !i + 2
    | "--fixtures-dir" when !i + 1 < len ->
        fixtures := argv.(!i + 1);
        i := !i + 2
    | "--check" ->
        check := true;
        incr i
    | _ -> incr i
  done;
  (!out, !fixtures, !check)

let handle_contract_generate argv =
  let output_dir, fixtures_dir, check = parse_contract_gen_args argv in
  match
    Camavel_http.Contract_ts.generate ~output_dir ~fixtures_dir ~check
      ~contracts:all_contracts ~routes:all_routes
  with
  | Ok manifest ->
      let status = if check then "up_to_date" else "generated" in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int manifest.schema_version);
            ("status", `String status);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int manifest.custom_fixtures_verified);
            ("driftedFiles", `List []);
            ( "files",
              `Assoc
                (List.map
                   (fun (k, v) -> (k, `String ("sha256:" ^ v)))
                   manifest.files) );
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 0
  | Error (Camavel_http.Contract_ts.Drift drifted) ->
      let msg =
        "Generated TypeScript artifacts are out of date: "
        ^ String.concat ", " drifted
      in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "drift");
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List (List.map (fun f -> `String f) drifted));
            ("files", `Assoc []);
            ("messages", `List [ `String msg ]);
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Fixture_errors errs) ->
      let messages =
        List.map
          (fun (e : Camavel_http.Contract_yojson.fixture_error) ->
            Printf.sprintf "%s (%s): %s" e.contract_name e.fixture e.reason)
          errs
      in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "fixture_error");
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List (List.map (fun m -> `String m) messages));
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Route_errors errs) ->
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "route_error");
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List (List.map (fun m -> `String m) errs));
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Io_error msg) ->
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "io_error");
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List [ `String msg ]);
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 2

let parse_db_check_args argv =
  let db_url = ref None in
  let sqlite_url = ref None in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len do
    match argv.(!i) with
    | "--database-url" when !i + 1 < len ->
        db_url := Some argv.(!i + 1);
        i := !i + 2
    | "--sqlite-url" when !i + 1 < len ->
        sqlite_url := Some argv.(!i + 1);
        i := !i + 2
    | _ -> incr i
  done;
  (!db_url, !sqlite_url)

let handle_db_check argv =
  Starter_app.Kernel.register_queries ();
  let db_url_opt, sqlite_url_opt = parse_db_check_args argv in
  match db_url_opt with
  | None ->
      print_endline
        (Yojson.Safe.to_string
           (`Assoc [ ("error", `String "Missing --database-url") ]));
      exit 2
  | Some raw_pg -> (
      match Camavel_db.Database_url.parse raw_pg with
      | Error err ->
          print_endline
            (Yojson.Safe.to_string
               (`Assoc
                  [
                    ( "error",
                      `String (Camavel_db.Database_url.error_to_string err) );
                  ]));
          exit 2
      | Ok parsed_pg -> (
          let pg_uri =
            Camavel_db.Database_url.expose_uri_for_driver parsed_pg
          in
          let sqlite_uri_res =
            match sqlite_url_opt with
            | None -> Ok None
            | Some raw_sq -> (
                match Camavel_db.Database_url.parse raw_sq with
                | Ok parsed_sq ->
                    Ok
                      (Some
                         (Camavel_db.Database_url.expose_uri_for_driver
                            parsed_sq))
                | Error err ->
                    Error (Camavel_db.Database_url.error_to_string err))
          in
          match sqlite_uri_res with
          | Error msg ->
              print_endline
                (Yojson.Safe.to_string (`Assoc [ ("error", `String msg) ]));
              exit 2
          | Ok sqlite_url -> (
              let entries = Camavel_db.Query_registry.all () in
              match
                Camavel_db.Db_check.run ~database_url:pg_uri ?sqlite_url
                  ~entries ()
              with
              | Error msg ->
                  print_endline
                    (Yojson.Safe.to_string (`Assoc [ ("error", `String msg) ]));
                  exit 4
              | Ok report ->
                  print_endline
                    (Yojson.Safe.to_string
                       (Camavel_db.Db_check.report_to_yojson report));
                  exit (if report.passed then 0 else 5))))

let () =
  if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-route-list-json"
  then handle_route_list_json ()
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-contract-generate"
  then handle_contract_generate Sys.argv
  else if
    Array.length Sys.argv >= 2 && String.equal Sys.argv.(1) "--camavel-db-check"
  then handle_db_check Sys.argv
  else
    Eio_main.run @@ fun _env ->
    Eio.Switch.run @@ fun sw ->
    Camavel.Application.with_managed_resources ~sw Starter_app.Kernel.app
      (fun () ->
        Printf.printf "%s ready (%s)\n%!"
          (Camavel.Application.app_name Starter_app.Kernel.app)
          Starter_app.Kernel.canary_summary)
