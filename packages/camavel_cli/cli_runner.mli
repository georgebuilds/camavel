val run : ?registry:Subcommand_registry.t -> argv:string array -> unit -> int
(** Evaluates [argv] against the [Cmdliner] root command group. Pre-scans [argv]
    for [--json] so Cmdliner usage/parse errors also emit a valid schemaVersion
    1 JSON error envelope on [stdout] alongside human help notes on [stderr],
    returning the integer exit code in [0..5]. *)
