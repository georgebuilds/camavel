(** Top-level Cmdliner subcommand registry wiring and argv dispatch. *)

(** {1 API} *)

val default_registry : unit -> Subcommand_registry.t
val run : ?registry:Subcommand_registry.t -> argv:string array -> unit -> int
