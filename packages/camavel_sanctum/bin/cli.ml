(* MIT License. Operator commands for personal access tokens. *)

module Store = Camavel_sanctum.Store
module Token = Camavel_sanctum.Token
module Prune = Camavel_sanctum.Prune

type response = {
  status : int;
  command : string;
  data : Yojson.Safe.t;
  errors : Yojson.Safe.t list;
  output : string;
}

let success ~command ~data ~output =
  { status = 0; command; data; errors = []; output }

let response_json result =
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("ok", `Bool (result.status = 0));
      ("command", `String result.command);
      ("data", result.data);
      ("errors", `List result.errors);
    ]

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI (defaults to DATABASE_URL env var or .env).")

let command_error ~command ~status ~code message =
  let item =
    `Assoc
      [
        ("code", `String code); ("message", `String message); ("details", `Null);
      ]
  in
  { status; command; data = `Null; errors = [ item ]; output = message }

let runtime_error ~command message =
  command_error ~command ~status:4 ~code:"runtime_error" message

let dotenv_database_url () =
  try
    let contents = In_channel.with_open_bin ".env" In_channel.input_all in
    match Camavel.Dotenv.parse_string contents with
    | Ok pairs -> List.assoc_opt "DATABASE_URL" pairs
    | Error _ -> None
  with Sys_error _ -> None

let resolve_database_url ~command raw_opt =
  let raw_opt =
    match raw_opt with
    | Some raw when String.length (String.trim raw) > 0 ->
        Some (String.trim raw)
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some raw when String.length (String.trim raw) > 0 ->
            Some (String.trim raw)
        | _ -> dotenv_database_url ())
  in
  match raw_opt with
  | None ->
      Error
        (command_error ~command ~status:3 ~code:"missing_database_url"
           "Missing database URL: pass --database-url URI, set DATABASE_URL, \
            or define DATABASE_URL in .env.")
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Ok parsed -> Ok parsed
      | Error _ ->
          Error
            (command_error ~command ~status:3 ~code:"invalid_database_url"
               "Invalid database URL."))

let with_pool database_url f =
  let uri = Camavel_db.Database_url.expose_uri_for_driver database_url in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let cfg =
    Camavel_db.Pool.default_config ~max_size:2
      ~application_name:"camavel_sanctum_cli" uri
  in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg
    (fun pool ->
      let now =
        match Ptime.of_float_s (Eio.Time.now stdenv#clock) with
        | Some now -> now
        | None -> Ptime.epoch
      in
      let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      f ~pool ~now ~clock)

let actor () =
  let user =
    match Sys.getenv_opt "USER" with
    | Some user when String.length (String.trim user) > 0 -> String.trim user
    | _ -> (
        match Unix.getlogin () with
        | login -> login
        | exception Unix.Unix_error _ -> "unknown")
  in
  "cli:" ^ user

let rfc3339 = Ptime.to_rfc3339 ~tz_offset_s:0

let find_user_by_email_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Cli.find_user_by_email_pg"
    ~module_path:"packages/camavel_sanctum/bin/cli.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT id::text FROM users WHERE email = ?")

let find_user_by_email_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Cli.find_user_by_email_sqlite"
    ~module_path:"packages/camavel_sanctum/bin/cli.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT id FROM users WHERE email = ?")

let find_user_id_by_email pool email =
  let find req name =
    Option.bind (Camavel_db.Query.On_pool.find_opt ~name pool req email)
      (fun raw ->
        match Camavel_shared.Ids.User_id.of_string raw with
        | Ok user_id -> Some user_id
        | Error _ -> None)
  in
  if Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres then
    find find_user_by_email_pg_req "sanctum.find_user_by_email"
  else find find_user_by_email_sqlite_req "sanctum.find_user_by_email"

let valid_duration raw =
  let raw = String.trim raw in
  let length = String.length raw in
  if length < 2 then Error "Use a duration such as 90d, 12h, 30m, or 45s."
  else
    let suffix = String.get raw (length - 1) in
    let number = String.sub raw 0 (length - 1) in
    match int_of_string_opt number with
    | None -> Error "Invalid --expires-in number."
    | Some value when value <= 0 -> Error "--expires-in must be positive."
    | Some value -> (
        let unit_seconds =
          match suffix with
          | 's' -> Some 1
          | 'm' -> Some 60
          | 'h' -> Some 3_600
          | 'd' -> Some 86_400
          | 'w' -> Some 604_800
          | _ -> None
        in
        match unit_seconds with
        | None -> Error "Invalid --expires-in unit: use s, m, h, d, or w."
        | Some unit when value > 365 * 86_400 / unit ->
            Error "--expires-in cannot exceed one year."
        | Some unit -> Ok (Ptime.Span.of_int_s (value * unit)))

let valid_name name =
  let length = String.length name in
  length >= 1 && length <= 80
  && not
       (String.exists
          (fun char ->
            let code = Char.code char in
            code < 0x20 || code = 0x7f)
          name)

let valid_ability name =
  let valid_char = function
    | 'a' .. 'z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  match String.split_on_char ':' name with
  | [ area; action ] ->
      String.length area > 0
      && String.length action > 0
      && String.for_all valid_char area
      && String.for_all valid_char action
  | _ -> false

let invalid_usage ~command message =
  command_error ~command ~status:2 ~code:"invalid_argument" message

let create ~pool ~clock ~user_id ~name ~abilities ~expires_at ~actor =
  if not (valid_name name) then
    Error "Token name must contain 1 to 80 characters and no control bytes."
  else if abilities = [] then Error "At least one --ability is required."
  else if not (List.for_all valid_ability abilities) then
    Error
      "Abilities must use lowercase letters, digits, and underscores in the \
       form area:action."
  else (
    Mirage_crypto_rng_unix.use_default ();
    let token = Token.generate () in
    let now =
      match Ptime.of_float_s (Eio.Time.now clock) with
      | Some now -> now
      | None -> Ptime.epoch
    in
    let id = Camavel.Uuid_v7.generate_string ~clock () in
    let inserted =
      Camavel_db.Tx.transaction pool (fun tx ->
          let row =
            Store.insert tx ~id ~user_id ~name
              ~lookup_id:(Token.lookup_id token) ~token_hash:(Token.hash token)
              ~abilities ~origin:Store.Cli ~created_at:now ~expires_at ()
          in
          ignore
            (Store.insert_event tx ~token_id:row.id ~user_id
               ~lookup_id:row.lookup_id ~event:Store.Created ~actor
               ~occurred_at:now ());
          Ok row)
    in
    match inserted with
    | Ok row ->
        let plain = Token.Plain.reveal (Token.plain token) in
        Ok (row, plain)
    | Error () -> Error "Could not insert the token row.")

let create_envelope (row : Store.token) plain =
  `Assoc
    [
      ("lookupId", `String row.lookup_id);
      ("token", `String plain);
      ("name", `String row.name);
      ("userId", `String (Camavel_shared.Ids.User_id.to_string row.user_id));
      ( "abilities",
        `List (List.map (fun ability -> `String ability) row.abilities) );
      ("origin", `String (Store.origin_to_string row.origin));
      ("expiresAt", `String (rfc3339 row.expires_at));
    ]

let create_action json db_url_opt user name abilities expires_in =
  let command = "token:create" in
  match resolve_database_url ~command db_url_opt with
  | Error result -> result
  | Ok database_url -> (
      match valid_duration expires_in with
      | Error message -> invalid_usage ~command message
      | Ok span -> (
          let run ~pool ~now ~clock =
            match find_user_id_by_email pool user with
            | None ->
                command_error ~command ~status:1 ~code:"user_not_found"
                  "No user with that email address."
            | Some user_id -> (
                let expires_at =
                  match Ptime.add_span now span with
                  | Some expires_at -> expires_at
                  | None -> now
                in
                match
                  create ~pool ~clock ~user_id ~name ~abilities ~expires_at
                    ~actor:(actor ())
                with
                | Ok (row, plain) ->
                    if json then
                      Printf.eprintf
                        "Created token %s, expires %s. The secret is shown \
                         only once.\n\
                         %!"
                        row.lookup_id (rfc3339 row.expires_at);
                    success ~command
                      ~data:(create_envelope row plain)
                      ~output:plain
                | Error message ->
                    command_error ~command ~status:4 ~code:"insert_failed"
                      message)
          in
          try with_pool database_url run
          with _ -> runtime_error ~command "Token creation failed."))

let is_base62 = function
  | '0' .. '9' | 'A' .. 'Z' | 'a' .. 'z' -> true
  | _ -> false

let valid_lookup_id lookup_id =
  String.length lookup_id = Token.lookup_id_length
  && String.for_all is_base62 lookup_id

let not_found ~command =
  command_error ~command ~status:1 ~code:"token_not_found"
    "No token with that lookup id."

let revoke_detail reason =
  `Assoc
    [
      ("reason", match reason with Some text -> `String text | None -> `Null);
    ]

let revoke_action db_url_opt lookup_id reason_text =
  let command = "token:revoke" in
  if not (valid_lookup_id lookup_id) then
    invalid_usage ~command "Supply the public 12-character lookup id."
  else
    match resolve_database_url ~command db_url_opt with
    | Error result -> result
    | Ok database_url -> (
        let run ~pool ~now ~clock:_ =
          match Store.find_by_lookup_id pool lookup_id with
          | None -> not_found ~command
          | Some row -> (
              let detail = revoke_detail reason_text in
              match
                Camavel_db.Tx.transaction pool (fun tx ->
                    let changed =
                      Store.revoke tx ~now ~id:row.id ~reason:Store.Operator
                    in
                    if changed then
                      ignore
                        (Store.insert_event tx ~token_id:row.id
                           ~user_id:row.user_id ~lookup_id:row.lookup_id
                           ~event:Store.Revoked ~actor:(actor ()) ~detail
                           ~occurred_at:now ());
                    Ok changed)
              with
              | Error () ->
                  command_error ~command ~status:4 ~code:"transaction_failed"
                    "Could not revoke the token."
              | Ok false ->
                  command_error ~command ~status:1 ~code:"already_revoked"
                    (Printf.sprintf "Token %s is already revoked." lookup_id)
              | Ok true ->
                  let data =
                    `Assoc
                      [
                        ("lookupId", `String row.lookup_id);
                        ("revoked", `Bool true);
                      ]
                  in
                  success ~command ~data
                    ~output:(Printf.sprintf "Revoked token %s." row.lookup_id))
        in
        try with_pool database_url run
        with _ -> runtime_error ~command "Token revocation failed.")

let revoke_user_action db_url_opt email reason_text =
  let command = "token:revoke-user" in
  match resolve_database_url ~command db_url_opt with
  | Error result -> result
  | Ok database_url -> (
      let run ~pool ~now ~clock:_ =
        match find_user_id_by_email pool email with
        | None ->
            command_error ~command ~status:1 ~code:"user_not_found"
              "No user with that email address."
        | Some user_id -> (
            let actor = actor () in
            let detail = revoke_detail reason_text in
            match
              Camavel_db.Tx.transaction pool (fun tx ->
                  Ok
                    (Store.revoke_all_for_user tx ~now ~user_id
                       ~reason:Store.Operator ~actor ~detail ()))
            with
            | Error () | (exception Camavel_db.Error.Db_error _) ->
                command_error ~command ~status:4 ~code:"transaction_failed"
                  "Could not revoke the account's tokens."
            | Ok rows ->
                let lookup_ids =
                  List.map snd rows |> List.sort String.compare
                in
                let count = List.length lookup_ids in
                let data =
                  `Assoc
                    [
                      ("count", `Int count);
                      ( "lookupIds",
                        `List (List.map (fun id -> `String id) lookup_ids) );
                    ]
                in
                let lines =
                  Printf.sprintf "Revoked %d token(s)." count
                  :: List.map (fun id -> "  " ^ id) lookup_ids
                in
                success ~command ~data ~output:(String.concat "\n" lines))
      in
      try with_pool database_url run
      with _ -> runtime_error ~command "Account token revocation failed.")

let prune_action db_url_opt dry_run retention_days event_retention_days =
  let command = "token:prune" in
  match resolve_database_url ~command db_url_opt with
  | Error result -> result
  | Ok database_url -> (
      let run ~pool ~now ~clock:_ =
        match
          Prune.run ~pool ~now ~retention_days ~event_retention_days ~dry_run ()
        with
        | Error (`Invalid_retention message) -> invalid_usage ~command message
        | Error `Transaction_failed ->
            command_error ~command ~status:4 ~code:"transaction_failed"
              "Could not prune tokens and audit events."
        | Ok report ->
            success ~command
              ~data:(Prune.report_to_yojson report)
              ~output:(Format.asprintf "%a" Prune.pp_report report)
      in
      try with_pool database_url run
      with _ -> runtime_error ~command "Token pruning failed.")

let state ~now (row : Store.token) =
  match row.revoked_at with
  | Some _ -> "revoked"
  | None ->
      if Ptime.compare now row.expires_at >= 0 then "expired" else "active"

(* Labels and other stored metadata can contain pasted credentials. A base62
   run at least as long as a secret also covers the hex digest and token body. *)
let redact_metadata text =
  let rec contains_secret index run =
    run >= Token.secret_length
    || index < String.length text
       && contains_secret (index + 1)
            (if is_base62 text.[index] then run + 1 else 0)
  in
  if contains_secret 0 0 then "<REDACTED>" else text

let metadata_json text = `String (redact_metadata text)
let optional_json encode = function None -> `Null | Some value -> encode value
let time_json time = `String (rfc3339 time)
let user_id_string = Camavel_shared.Ids.User_id.to_string

let token_metadata ~now ~owner_email (row : Store.token) =
  `Assoc
    [
      ("lookupId", metadata_json row.lookup_id);
      ("name", metadata_json row.name);
      ("userId", metadata_json (user_id_string row.user_id));
      ("ownerEmail", optional_json metadata_json owner_email);
      ("abilities", `List (List.map metadata_json row.abilities));
      ("origin", `String (Store.origin_to_string row.origin));
      ("originRef", optional_json metadata_json row.origin_ref);
      ("createdAt", time_json row.created_at);
      ("expiresAt", time_json row.expires_at);
      ("lastUsedAt", optional_json time_json row.last_used_at);
      ("revokedAt", optional_json time_json row.revoked_at);
      ( "revokedReason",
        optional_json
          (fun reason -> `String (Store.revocation_reason_to_string reason))
          row.revoked_reason );
      ("state", `String (state ~now row));
    ]

let event_metadata (event : Store.event) =
  `Assoc
    [
      ("id", `String (Int64.to_string event.id));
      ("event", `String (Store.event_kind_to_string event.event));
      ("actor", metadata_json event.actor);
      ("occurredAt", time_json event.occurred_at);
    ]

let owner_label ~owner_email (row : Store.token) =
  Option.value owner_email ~default:(user_id_string row.user_id)

let list_action db_url_opt user include_revoked =
  let command = "token:list" in
  match resolve_database_url ~command db_url_opt with
  | Error result -> result
  | Ok database_url -> (
      let run ~pool ~now ~clock:_ =
        let rows =
          match user with
          | None -> Some (Store.list_all pool)
          | Some email ->
              Option.map (Store.list_for_user pool)
                (find_user_id_by_email pool email)
        in
        match rows with
        | None ->
            command_error ~command ~status:1 ~code:"user_not_found"
              "No user with that email address."
        | Some rows ->
            let rows =
              List.filter
                (fun (row : Store.token) ->
                  include_revoked || row.revoked_at = None)
                rows
            in
            let owners = Hashtbl.create 16 in
            let rows =
              List.map
                (fun (row : Store.token) ->
                  let owner_email =
                    match Hashtbl.find_opt owners row.user_id with
                    | Some email -> email
                    | None ->
                        let email =
                          Store.find_user_email_by_id pool row.user_id
                        in
                        Hashtbl.add owners row.user_id email;
                        email
                  in
                  (row, owner_email))
                rows
            in
            let tokens =
              List.map
                (fun (row, owner_email) -> token_metadata ~now ~owner_email row)
                rows
            in
            let header =
              "LOOKUP        OWNER                          \
               NAME                  STATE      EXPIRES"
            in
            let lines =
              List.map
                (fun ((row : Store.token), owner_email) ->
                  Printf.sprintf "%-13s %-30S %-21S %-10s %s"
                    (String.escaped (redact_metadata row.lookup_id))
                    (redact_metadata (owner_label ~owner_email row))
                    (redact_metadata row.name) (state ~now row)
                    (rfc3339 row.expires_at))
                rows
            in
            success ~command
              ~data:
                (`Assoc
                   [
                     ("count", `Int (List.length rows)); ("tokens", `List tokens);
                   ])
              ~output:(String.concat "\n" (header :: lines))
      in
      try with_pool database_url run
      with _ -> runtime_error ~command "Token listing failed.")

let show_action db_url_opt lookup_id =
  let command = "token:show" in
  if not (valid_lookup_id lookup_id) then
    invalid_usage ~command "Supply the public 12-character lookup id."
  else
    match resolve_database_url ~command db_url_opt with
    | Error result -> result
    | Ok database_url -> (
        let run ~pool ~now ~clock:_ =
          match Store.find_by_lookup_id pool lookup_id with
          | None -> not_found ~command
          | Some row ->
              let owner_email = Store.find_user_email_by_id pool row.user_id in
              let events =
                Store.list_events_for_token pool ~token_id:row.id ~limit:50
              in
              let when_known time =
                Option.fold ~none:"never" ~some:rfc3339 time
              in
              let lines =
                [
                  Printf.sprintf "lookup=%s name=%S owner=%S state=%s" lookup_id
                    (redact_metadata row.name)
                    (redact_metadata (owner_label ~owner_email row))
                    (state ~now row);
                  Printf.sprintf "abilities=%S origin=%s expires=%s"
                    (String.concat ", "
                       (List.map redact_metadata row.abilities))
                    (Store.origin_to_string row.origin)
                    (rfc3339 row.expires_at);
                  Printf.sprintf "created=%s last_used=%s revoked=%s"
                    (rfc3339 row.created_at)
                    (when_known row.last_used_at)
                    (when_known row.revoked_at);
                ]
              in
              let event_lines =
                List.map
                  (fun (event : Store.event) ->
                    Printf.sprintf "event=%s actor=%S at=%s"
                      (Store.event_kind_to_string event.event)
                      (redact_metadata event.actor)
                      (rfc3339 event.occurred_at))
                  events
              in
              success ~command
                ~data:
                  (`Assoc
                     [
                       ("token", token_metadata ~now ~owner_email row);
                       ("events", `List (List.map event_metadata events));
                     ])
                ~output:(String.concat "\n" (lines @ event_lines))
        in
        try with_pool database_url run
        with _ -> runtime_error ~command "Token lookup failed.")

let user_arg =
  Cmdliner.Arg.(
    required
    & opt (some string) None
    & info [ "user" ] ~docv:"EMAIL" ~doc:"Owner email address.")

let name_arg =
  Cmdliner.Arg.(
    required
    & opt (some string) None
    & info [ "name" ] ~docv:"NAME" ~doc:"Token label, 1 to 80 characters.")

let abilities_arg =
  Cmdliner.Arg.(
    value & opt_all string []
    & info [ "ability" ] ~docv:"ABILITY"
        ~doc:"Required ability name in area:action form. Repeat the flag.")

let expires_in_arg =
  Cmdliner.Arg.(
    value & opt string "90d"
    & info [ "expires-in" ] ~docv:"DURATION"
        ~doc:
          "Lifetime such as 30d, 12h, or 45m (default 90d, maximum one year).")

let lookup_arg =
  Cmdliner.Arg.(
    required
    & pos 0 (some string) None
    & info [] ~docv:"LOOKUP_ID" ~doc:"Public 12-character lookup id.")

let reason_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "reason" ] ~docv:"TEXT"
        ~doc:"Optional operator note stored on the revoke event.")

let create_cmd =
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:create"
       ~doc:"Create a personal access token and print the secret once.")
    Cmdliner.Term.(
      const (fun json db user name abilities expires ->
          (json, create_action json db user name abilities expires))
      $ json_flag $ database_url_arg $ user_arg $ name_arg $ abilities_arg
      $ expires_in_arg)

let revoke_cmd =
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:revoke"
       ~doc:"Revoke one token by its public lookup id.")
    Cmdliner.Term.(
      const (fun json db lookup reason ->
          (json, revoke_action db lookup reason))
      $ json_flag $ database_url_arg $ lookup_arg $ reason_arg)

let list_cmd =
  let user =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "user" ] ~docv:"EMAIL" ~doc:"Filter by owner email.")
  in
  let include_revoked =
    Cmdliner.Arg.(
      value & flag & info [ "include-revoked" ] ~doc:"Include revoked tokens.")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:list" ~doc:"List personal access token metadata.")
    Cmdliner.Term.(
      const (fun json db user include_revoked ->
          (json, list_action db user include_revoked))
      $ json_flag $ database_url_arg $ user $ include_revoked)

let show_cmd =
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:show"
       ~doc:"Show token metadata and recent audit events by public lookup id.")
    Cmdliner.Term.(
      const (fun json db lookup -> (json, show_action db lookup))
      $ json_flag $ database_url_arg $ lookup_arg)

let revoke_user_cmd =
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:revoke-user"
       ~doc:"Revoke all unrevoked tokens for one account.")
    Cmdliner.Term.(
      const (fun json db user reason ->
          (json, revoke_user_action db user reason))
      $ json_flag $ database_url_arg $ user_arg $ reason_arg)

let prune_cmd =
  let dry_run =
    Cmdliner.Arg.(
      value & flag
      & info [ "dry-run" ] ~doc:"Count eligible rows without deleting them.")
  in
  let retention_days =
    Cmdliner.Arg.(
      value
      & opt int Prune.default_retention_days
      & info [ "retention-days" ] ~docv:"DAYS"
          ~doc:"Token retention in days (default 30).")
  in
  let event_retention_days =
    Cmdliner.Arg.(
      value
      & opt int Prune.default_event_retention_days
      & info [ "event-retention-days" ] ~docv:"DAYS"
          ~doc:"Audit event retention in days (default 365).")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "token:prune"
       ~doc:
         "Delete token rows and audit events older than their retention \
          cutoffs.")
    Cmdliner.Term.(
      const (fun json db dry_run retention_days event_retention_days ->
          (json, prune_action db dry_run retention_days event_retention_days))
      $ json_flag $ database_url_arg $ dry_run $ retention_days
      $ event_retention_days)

let run ~argv =
  let info =
    Cmdliner.Cmd.info "camavel-sanctum" ~version:Camavel.Version.current
      ~doc:"Manage Camavel personal access tokens."
  in
  let cmd =
    Cmdliner.Cmd.group info
      [ create_cmd; list_cmd; show_cmd; revoke_cmd; revoke_user_cmd; prune_cmd ]
  in
  let diagnostics = Format.make_formatter (fun _ _ _ -> ()) (fun () -> ()) in
  (* Cmdliner diagnostics can quote raw arguments, including a pasted token. *)
  let print_result ~json result =
    if result.status <> 0 then prerr_endline result.output;
    if json then print_endline (Yojson.Safe.to_string (response_json result))
    else if result.status = 0 then print_endline result.output;
    result.status
  in
  match Cmdliner.Cmd.eval_value ~err:diagnostics ~argv cmd with
  | Ok (`Help | `Version) -> 0
  | Ok (`Ok (json, result)) -> print_result ~json result
  | Error _ ->
      let json = Array.exists (String.equal "--json") argv in
      print_result ~json
        (invalid_usage ~command:"cli"
           "Invalid command or arguments. See --help.")
