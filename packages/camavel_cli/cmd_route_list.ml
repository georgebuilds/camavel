module Route = Camavel_shared.Route

let route_meta_to_yojson (r : Route.Meta.t) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String r.name);
      ("group", `String (Route.Group.to_string r.group));
      ("method", `String (Route.Method.to_string r.meth));
      ("access", `String r.access);
      ("pattern", `String r.pattern);
      ( "params",
        `List
          (List.map
             (fun (p : Route.Meta.param_meta) ->
               `Assoc
                 [ ("name", `String p.name); ("tsType", `String p.ts_type) ])
             r.params) );
    ]

let param_meta_of_yojson = function
  | `Assoc kvs -> (
      match (List.assoc_opt "name" kvs, List.assoc_opt "tsType" kvs) with
      | Some (`String name), Some (`String ts_type) ->
          Ok { Route.Meta.name; ts_type }
      | _ -> Error "Invalid route param metadata JSON")
  | _ -> Error "Expected JSON object for route param metadata"

let route_meta_of_yojson = function
  | `Assoc kvs -> (
      match
        ( List.assoc_opt "name" kvs,
          List.assoc_opt "group" kvs,
          List.assoc_opt "method" kvs,
          List.assoc_opt "access" kvs,
          List.assoc_opt "pattern" kvs,
          List.assoc_opt "params" kvs )
      with
      | ( Some (`String name),
          Some (`String group_s),
          Some (`String meth_s),
          Some (`String access),
          Some (`String pattern),
          Some (`List param_jsons) ) -> (
          match
            (Route.Group.of_string group_s, Route.Method.of_string meth_s)
          with
          | Some group, Some meth ->
              let rec parse_params acc = function
                | [] ->
                    Ok
                      {
                        Route.Meta.name;
                        group;
                        meth;
                        access;
                        pattern;
                        params = List.rev acc;
                      }
                | p :: tl -> (
                    match param_meta_of_yojson p with
                    | Ok pm -> parse_params (pm :: acc) tl
                    | Error _ as e -> e)
              in
              parse_params [] param_jsons
          | None, _ -> Error ("Unknown route group: " ^ group_s)
          | _, None -> Error ("Unknown HTTP method: " ^ meth_s))
      | _ -> Error "Missing required fields in route metadata JSON")
  | _ -> Error "Expected JSON object for route metadata"

let format_table (routes : Route.Meta.t list) : string list =
  let rows =
    List.map
      (fun (r : Route.Meta.t) ->
        ( Route.Method.to_string r.meth,
          Route.Group.to_string r.group,
          r.access,
          r.name,
          r.pattern ))
      routes
  in
  let max_w base f =
    List.fold_left (fun acc row -> max acc (String.length (f row))) base rows
  in
  let w_m = max_w 6 (fun (m, _, _, _, _) -> m) in
  let w_g = max_w 5 (fun (_, g, _, _, _) -> g) in
  let w_a = max_w 6 (fun (_, _, a, _, _) -> a) in
  let w_n = max_w 4 (fun (_, _, _, n, _) -> n) in
  let fmt m g a n p =
    Printf.sprintf "%-*s  %-*s  %-*s  %-*s  %s" w_m m w_g g w_a a w_n n p
  in
  fmt "METHOD" "GROUP" "ACCESS" "NAME" "PATTERN"
  :: List.map (fun (m, g, a, n, p) -> fmt m g a n p) rows

let run_with_routes ?group (routes : Route.Meta.t list) =
  match Route.Meta.validate_unique routes with
  | Error errs ->
      let error_items =
        List.map
          (fun msg ->
            { Cli_json.code = "duplicate_route"; message = msg; details = None })
          errs
      in
      let data =
        `Assoc
          [
            ("status", `String "invalid");
            ("errors", `List (List.map (fun s -> `String s) errs));
          ]
      in
      let envelope =
        Cli_json.error_envelope ~command:"route:list" ~data ~errors:error_items
          ()
      in
      (Exit_code.Validation_failed, envelope, errs)
  | Ok () ->
      let filtered =
        match group with
        | None -> routes
        | Some g -> List.filter (fun (r : Route.Meta.t) -> r.group = g) routes
      in
      let data =
        `Assoc
          [
            ("status", `String "ok");
            ("count", `Int (List.length filtered));
            ("routes", `List (List.map route_meta_to_yojson filtered));
          ]
      in
      let envelope = Cli_json.ok_envelope ~command:"route:list" ~data in
      let human = format_table filtered in
      (Exit_code.Ok, envelope, human)

let load_routes_from_app ?app_bin () =
  match App_introspect.resolve_app_binary ?app_bin () with
  | Error msg -> Error msg
  | Ok bin -> (
      match
        App_introspect.run_app_json ~app_bin:bin
          ~args:[ "--camavel-route-list-json" ]
      with
      | Error msg -> Error msg
      | Ok (_code, json) -> (
          match json with
          | `Assoc kvs -> (
              match List.assoc_opt "routes" kvs with
              | Some (`List items) ->
                  let rec loop acc = function
                    | [] -> Ok (List.rev acc)
                    | item :: tl -> (
                        match route_meta_of_yojson item with
                        | Ok r -> loop (r :: acc) tl
                        | Error _ as e -> e)
                  in
                  loop [] items
              | _ -> Error "App introspection response missing 'routes' array")
          | _ -> Error "Expected JSON object from app route introspection"))

let entry ?routes () : Subcommand_registry.entry =
  let name = "route:list" in
  let synopsis =
    "List registered HTTP routes, methods, groups, and access tiers."
  in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let group_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "group" ] ~docv:"GROUP"
          ~doc:"Filter routes by group ('web' or 'api').")
  in
  let app_bin_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "app-bin" ] ~docv:"PATH"
          ~doc:"Path to built application executable for route introspection.")
  in
  let action _json group_opt app_bin =
    let parsed_group =
      match group_opt with
      | None -> Ok None
      | Some raw -> (
          match Route.Group.of_string raw with
          | Some g -> Ok (Some g)
          | None ->
              Error
                (Printf.sprintf
                   "Invalid --group value %S: expected 'web' or 'api'." raw))
    in
    match parsed_group with
    | Error msg ->
        let envelope =
          Cli_json.error_envelope ~command:name
            ~errors:
              [
                {
                  Cli_json.code = "cli_usage_error";
                  message = msg;
                  details = None;
                };
              ]
            ()
        in
        (Exit_code.Usage_error, envelope, [ msg ])
    | Ok group -> (
        let resolved_routes =
          match routes with
          | Some rs -> Ok rs
          | None -> load_routes_from_app ?app_bin ()
        in
        match resolved_routes with
        | Ok rs -> run_with_routes ?group rs
        | Error msg ->
            let envelope =
              Cli_json.error_envelope ~command:name
                ~errors:
                  [
                    {
                      Cli_json.code = "cli_usage_error";
                      message = msg;
                      details = None;
                    };
                  ]
                ()
            in
            (Exit_code.Usage_error, envelope, [ msg ]))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(const action $ json_flag $ group_arg $ app_bin_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
