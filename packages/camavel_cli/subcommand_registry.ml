type entry = {
  name : string;
  synopsis : string;
  implemented : bool;
  cmd : (Exit_code.t * Cli_json.envelope * string list) Cmdliner.Cmd.t;
}

type t = { mutable entries : entry list }

let canonical_specs : (string * string) list =
  [
    ("version", "Display Camavel framework and toolchain version information.");
    ("new", "Scaffold a new Camavel application project.");
    ("dev", "Start the live-reloading Camavel development supervisor.");
    ( "tinker",
      "Launch an interactive REPL loaded with the application environment." );
    ("migrate", "Run pending SQL database migrations.");
    ("migrate:status", "Show applied and pending SQL database migrations.");
    ( "migrate:pretend",
      "Preview SQL statements for pending migrations without applying them." );
    ( "migrate:check-drift",
      "Compare live database schema against the expected migration state." );
    ( "db:check",
      "Verify registered database queries against the live PostgreSQL catalog."
    );
    ( "route:list",
      "List registered HTTP routes, methods, groups, and access tiers." );
    ( "contract:generate",
      "Generate or check TypeScript contracts and route helpers." );
    ( "doctor",
      "Verify local toolchain, native library paths, and runtime prerequisites."
    );
    ( "config:check",
      "Verify production configuration, key entropy, Vite manifest, and proxy \
       CIDR invariants." );
    ( "healthcheck",
      "Probe local /healthz or /readyz endpoints over HTTP/1.1 without \
       external tools." );
    ("skills:check", "Compile-check bundled Camavel skill snippets.");
    ( "queue:work",
      "Run durable background queue workers against PostgreSQL 16 or SQLite 3."
    );
    ("queue:failed", "Inspect archived dead-letter rows in failed_jobs.");
    ( "queue:retry",
      "Replay one failed job by ID or all matching rows from failed_jobs." );
    ("schedule:list", "List registered scheduled tasks and next due timestamps.");
    ( "schedule:run",
      "Evaluate and execute due scheduled tasks for one minute tick." );
    ( "schedule:work",
      "Run the continuous minute-aligned task scheduler with graceful SIGTERM \
       drain." );
    ("workflow:list", "List durable workflow runs ordered newest first.");
    ( "workflow:inspect",
      "Inspect one durable workflow run, its memoized steps, and buffered \
       events." );
    ( "workflow:retry",
      "Retry a failed durable workflow run while preserving completed memoized \
       steps." );
    ( "workflow:cancel",
      "Cancel an active or parked workflow run and trigger reverse saga \
       compensation when required." );
    ("make:migration", "Generate a new timestamped SQL migration file.");
    ("make:controller", "Generate a new HTTP controller module.");
    ("make:request", "Generate a new request validation module.");
    ("make:model", "Generate a new domain model module.");
    ("make:job", "Generate a new background job module.");
    ("make:policy", "Generate a new authorization policy module.");
    ("make:mail", "Generate a new mailable module.");
  ]

let canonical_grammar = List.map fst canonical_specs

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ] ~doc:"Emit deterministic JSON output on stdout.")

let make_version_entry () =
  let name = "version" in
  let synopsis = List.assoc name canonical_specs in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let action _json =
    let data =
      `Assoc
        [
          ("name", `String "camavel");
          ("version", `String Camavel.Version.current);
          ("ocaml", `String Camavel.Version.ocaml_target);
          ("tagline", `String Camavel.Version.tagline);
        ]
    in
    let envelope = Cli_json.ok_envelope ~command:name ~data in
    let human =
      [
        Printf.sprintf "camavel %s (OCaml %s)" Camavel.Version.current
          Camavel.Version.ocaml_target;
      ]
    in
    (Exit_code.Ok, envelope, human)
  in
  let cmd = Cmdliner.Cmd.v info Cmdliner.Term.(const action $ json_flag) in
  { name; synopsis; implemented = true; cmd }

let make_placeholder_entry ~name ~synopsis =
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let extra_args =
    Cmdliner.Arg.(value & pos_all string [] & info [] ~docv:"ARGS")
  in
  let action _json _args =
    let msg =
      Printf.sprintf
        "Subcommand '%s' is registered as a skeleton slot and has not been \
         wired yet."
        name
    in
    let error_item =
      {
        Cli_json.code = "not_implemented";
        message = msg;
        details = Some (`Assoc [ ("subcommand", `String name) ]);
      }
    in
    let envelope =
      Cli_json.error_envelope ~command:name ~errors:[ error_item ] ()
    in
    (Exit_code.Usage_error, envelope, [ msg ])
  in
  let cmd =
    Cmdliner.Cmd.v info Cmdliner.Term.(const action $ json_flag $ extra_args)
  in
  { name; synopsis; implemented = false; cmd }

let create_default () =
  let entries =
    List.map
      (fun (name, synopsis) ->
        if String.equal name "version" then make_version_entry ()
        else make_placeholder_entry ~name ~synopsis)
      canonical_specs
  in
  { entries }

let find t name =
  List.find_opt (fun entry -> String.equal entry.name name) t.entries

let register t entry =
  match find t entry.name with
  | Some _ -> Error (`Duplicate_subcommand entry.name)
  | None ->
      t.entries <- t.entries @ [ entry ];
      Ok ()

let register_or_replace t entry =
  let replaced = ref false in
  let updated =
    List.map
      (fun existing ->
        if String.equal existing.name entry.name then (
          replaced := true;
          entry)
        else existing)
      t.entries
  in
  if !replaced then t.entries <- updated else t.entries <- t.entries @ [ entry ]

let list_entries t = t.entries
