(** Cmdliner subcommand implementing [camavel route:list] route table
    introspection. *)

(** {1 API} *)

val route_meta_to_yojson : Camavel_shared.Route.Meta.t -> Yojson.Safe.t

val route_meta_of_yojson :
  Yojson.Safe.t -> (Camavel_shared.Route.Meta.t, string) result

val run_with_routes :
  ?group:Camavel_shared.Route.Group.t ->
  Camavel_shared.Route.Meta.t list ->
  Exit_code.t * Cli_json.envelope * string list

val entry :
  ?routes:Camavel_shared.Route.Meta.t list -> unit -> Subcommand_registry.entry
