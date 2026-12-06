(** Typed extension hooks for registering routes, CLI subcommands, migrations,
    and Eio switch-managed resources. *)

(** {1 Types and operations} *)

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

type t

val empty : app_name:string -> t
val app_name : t -> string
val with_routes : Camavel_shared.Route.Meta.t list -> t -> t
val routes : t -> Camavel_shared.Route.Meta.t list
val with_cli_commands : cli_subcommand list -> t -> t
val cli_commands : t -> cli_subcommand list
val with_migrations : Camavel_migrations.Migration_source.t -> t -> t
val migration_sources : t -> Camavel_migrations.Migration_source.t list

val with_resource :
  label:string ->
  acquire:(sw:Eio.Switch.t -> 'res) ->
  release:('res -> unit) ->
  t ->
  t

val resources : t -> managed_resource list

val with_managed_resources : sw:Eio.Switch.t -> t -> (unit -> 'a) -> 'a
(** Runs [fn] inside an Eio switch after acquiring all registered resources in
    registration order, guaranteeing release callbacks run in reverse (LIFO)
    order under [Eio.Cancel.protect] on normal return, exception, or
    cancellation. *)
