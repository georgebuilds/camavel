type cli_invocation = { args : string list; json : bool }

type cli_error = {
  code : string;
  message : string;
  details : Yojson.Safe.t option;
}

type cli_outcome = {
  exit_code : int;
  data : Yojson.Safe.t;
  human_lines : string list;
  errors : cli_error list;
}

type cli_subcommand = {
  name : string;
  synopsis : string;
  owner_hint : string option;
  run : cli_invocation -> cli_outcome;
}

type managed_resource = {
  label : string;
  acquire_and_register : sw:Eio.Switch.t -> unit;
}

type t = {
  app_name : string;
  routes_rev : Camavel_shared.Route.Meta.t list;
  cli_commands_rev : cli_subcommand list;
  migration_sources_rev : Camavel_migrations.Migration_source.t list;
  resources_rev : managed_resource list;
}

let empty ~app_name =
  {
    app_name;
    routes_rev = [];
    cli_commands_rev = [];
    migration_sources_rev = [];
    resources_rev = [];
  }

let app_name t = t.app_name

let with_routes new_routes t =
  { t with routes_rev = List.rev_append new_routes t.routes_rev }

let routes t = List.rev t.routes_rev

let with_cli_commands cmds t =
  { t with cli_commands_rev = List.rev_append cmds t.cli_commands_rev }

let cli_commands t = List.rev t.cli_commands_rev

let with_migrations src t =
  { t with migration_sources_rev = src :: t.migration_sources_rev }

let migration_sources t = List.rev t.migration_sources_rev

let with_resource ~label ~acquire ~release t =
  let acquire_and_register ~sw =
    let res = acquire ~sw in
    Eio.Switch.on_release sw (fun () ->
        Eio.Cancel.protect (fun () -> release res))
  in
  let entry = { label; acquire_and_register } in
  { t with resources_rev = entry :: t.resources_rev }

let resources t = List.rev t.resources_rev

let with_managed_resources ~sw t fn =
  Eio.Switch.check sw;
  Eio.Switch.run (fun inner_sw ->
      List.iter
        (fun resource -> resource.acquire_and_register ~sw:inner_sw)
        (resources t);
      fn ())
