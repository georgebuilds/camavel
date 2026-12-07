(** Durable workflow inspection, retry, and cancellation CLI subcommands
    ([workflow:list], [workflow:inspect], [workflow:retry], and
    [workflow:cancel]). *)

(** {1 API} *)

val list_entry : unit -> Subcommand_registry.entry
(** Implements
    [camavel workflow:list [--status STATUS] [--workflow NAME] [--limit N]
     [--database-url URI] [--json]]. *)

val inspect_entry : unit -> Subcommand_registry.entry
(** Implements
    [camavel workflow:inspect <run-id> [--database-url URI] [--json]]. *)

val retry_entry : unit -> Subcommand_registry.entry
(** Implements [camavel workflow:retry <run-id> [--database-url URI] [--json]].
*)

val cancel_entry : unit -> Subcommand_registry.entry
(** Implements
    [camavel workflow:cancel <run-id> [--reason TEXT] [--database-url URI]
     [--json]]. *)

val register_all : Subcommand_registry.t -> unit
