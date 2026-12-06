(** Code generator subcommands ([make:controller], [make:request], [make:model],
    [make:job], [make:policy], [make:mail]). *)

(** {1 Types and operations} *)

type kind =
  | Controller of { resource : bool; html : bool }
  | Request
  | Model of { with_migration : bool }
  | Job of { queue : string }
  | Policy
  | Mail

type registration_snippet = { file : string; snippet : string }

val validate_module_name :
  string ->
  ( string * string,
    [ `Path_traversal of string | `Invalid_name of string ] )
  result
(** Validates an OCaml module stem: rejects path separators (['/'], ['\\']),
    parent segments ([".."]), dots, NUL bytes, lowercase-leading identifiers,
    and OCaml keywords. Distinguishes [`Path_traversal] from [`Invalid_name] so
    CLI error envelopes report deterministic codes. *)

val to_ts_pascal : string -> string
(** Converts a [snake_case] stem (such as ["blog_post"]) into idiomatic
    TypeScript / Inertia [PascalCase] (["BlogPost"]). *)

val pluralize : string -> string
(** Pluralizes a [snake_case] model stem cleanly (e.g. ["api_key"] ->
    ["api_keys"], ["category"] -> ["categories"], ["address"] -> ["addresses"],
    ["box"] -> ["boxes"], ["watch"] -> ["watches"], ["dish"] -> ["dishes"]). *)

val run_make :
  ?root_override:string ->
  kind:kind ->
  raw_name:string ->
  force:bool ->
  json:bool ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val subcommands : Subcommand_registry.entry list
