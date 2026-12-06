let all_routes : Shared.Route.Meta.t list =
  Shared.Web_paths.all_meta @ Shared.Api_paths.all_meta

let route_to_json (r : Shared.Route.Meta.t) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String r.name);
      ("group", `String (Shared.Route.Group.to_string r.group));
      ("method", `String (Shared.Route.Method.to_string r.meth));
      ("access", `String r.access);
      ("pattern", `String r.pattern);
      ( "params",
        `List
          (List.map
             (fun (p : Shared.Route.Meta.param_meta) ->
               `Assoc [ ("name", `String p.name); ("tsType", `String p.ts_type) ])
             r.params) );
    ]

let print_json () =
  let doc =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("routes", `List (List.map route_to_json all_routes));
      ]
  in
  print_endline (Yojson.Safe.pretty_to_string doc)

let print_table () =
  Printf.printf "%-8s %-6s %-14s %-20s %s\n" "METHOD" "GROUP" "ACCESS" "NAME" "PATTERN";
  List.iter
    (fun (r : Shared.Route.Meta.t) ->
      Printf.printf "%-8s %-6s %-14s %-20s %s\n"
        (Shared.Route.Method.to_string r.meth)
        (Shared.Route.Group.to_string r.group)
        r.access r.name r.pattern)
    all_routes

let run json_flag =
  if json_flag then print_json () else print_table ()

let () =
  let open Cmdliner in
  let json_arg =
    let doc = "Emit deterministic schemaVersion 1 JSON to stdout." in
    Arg.(value & flag & info [ "json" ] ~doc)
  in
  let cmd =
    let info = Cmd.info "route-list" ~doc:"List registered application routes." in
    Cmd.v info Term.(const run $ json_arg)
  in
  exit (Cmd.eval cmd)
