module Contract_ts = App.Framework.Contract_ts

let all_contracts : Contract_ts.registered list =
  [
    Contract_ts.Registered Shared.Posts_contract.post_status_dto;
    Contract_ts.Registered Shared.Posts_contract.post_dto;
    Contract_ts.Registered Shared.Posts_contract.posts_index_props;
    Contract_ts.Registered Shared.Posts_contract.posts_edit_props;
    Contract_ts.Registered Shared.Posts_contract.update_post_input;
  ]

let all_routes : Shared.Route.Meta.t list =
  Shared.Web_paths.all_meta @ Shared.Api_paths.all_meta

let run output_dir check =
  match
    Contract_ts.generate ~output_dir ~check ~contracts:all_contracts ~routes:all_routes
  with
  | Ok manifest ->
      let json =
        `Assoc
          [
            ("schemaVersion", `Int manifest.schema_version);
            ("status", `String (if check then "up_to_date" else "generated"));
            ("outputDir", `String output_dir);
            ( "files",
              `Assoc (List.map (fun (k, v) -> (k, `String v)) manifest.files) );
          ]
      in
      print_endline (Yojson.Safe.pretty_to_string json);
      `Ok ()
  | Error (`Drift files) ->
      prerr_endline
        ("contract-gen drift detected in: " ^ String.concat ", " files);
      `Error (false, "Generated TypeScript artifacts are out of date.")
  | Error (`Io_error msg) ->
      `Error (false, "I/O error: " ^ msg)

let () =
  let open Cmdliner in
  let out_arg =
    let doc = "Output directory for generated TypeScript artifacts." in
    Arg.(value & opt string "resources/js/generated" & info [ "out"; "o" ] ~docv:"DIR" ~doc)
  in
  let check_arg =
    let doc = "Verify existing artifacts match without modifying disk." in
    Arg.(value & flag & info [ "check" ] ~doc)
  in
  let cmd =
    let info = Cmd.info "contract-gen" ~doc:"Generate TypeScript contracts and routes." in
    Cmd.v info Term.(ret (const run $ out_arg $ check_arg))
  in
  exit (Cmd.eval cmd)
