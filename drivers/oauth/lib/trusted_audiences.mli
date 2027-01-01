(* MIT License. Internal: rules for [Provider.config.trusted_audiences]. *)

val check : string list -> (unit, string) result
(** Refuses an empty entry and a repeated one. The error continues the name of
    the setting, for example [has an empty entry]. *)

val parse : string -> (string list, string) result
(** Reads a comma-separated list, and also refuses a blank one. Spaces around an
    entry are ignored. *)
