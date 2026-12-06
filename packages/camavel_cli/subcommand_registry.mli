(** Extensible registry of CLI subcommands supporting application and extension
    hook registration. *)

(** {1 Types and operations} *)

type entry = {
  name : string;
  synopsis : string;
  implemented : bool;
  cmd : (Exit_code.t * Cli_json.envelope * string list) Cmdliner.Cmd.t;
}

type t

val create_default : unit -> t
val register : t -> entry -> (unit, [ `Duplicate_subcommand of string ]) result
val register_or_replace : t -> entry -> unit
val list_entries : t -> entry list
val find : t -> string -> entry option

val canonical_grammar : string list
(** Canonical shared subcommand names pre-seeded in [create_default ()]:
    [version], [new], [dev], [tinker], [migrate], [migrate:status],
    [migrate:pretend], [migrate:check-drift], [db:check], [route:list],
    [contract:generate], [doctor], [skills:check], [queue:work], [queue:failed],
    [queue:retry], [make:migration], [make:controller], [make:request],
    [make:model], [make:job], [make:policy], and [make:mail]. *)
