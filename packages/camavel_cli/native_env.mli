(** Platform native C-library environment detection ([libpq], [sqlite3],
    [libargon2], [libffi]) for child processes. *)

(** {1 Types and operations} *)

type resolution = {
  library_dirs : string list;
  pkgconfig_dirs : string list;
  include_dirs : string list;
  bin_dirs : string list;
}

val detect :
  ?is_macos:bool ->
  ?probe_roots:string list ->
  ?dir_exists:(string -> bool) ->
  unit ->
  resolution
(** Probes candidate macOS Homebrew prefixes (defaulting to [/opt/homebrew] and
    [/usr/local] when running on Darwin, or an explicit [~probe_roots] list in
    tests) for
    [opt/{libpq,sqlite,argon2,libffi}/{lib,lib/pkgconfig,include,bin}],
    returning only existing directories without duplicates. *)

val apply_to_env :
  resolution -> (string * string) list -> (string * string) list
(** Merges [resolution] ahead of an existing environment alist (preserving user
    entries and deduplicating path segments) for [LIBRARY_PATH],
    [PKG_CONFIG_PATH], [C_INCLUDE_PATH], and [PATH]. *)

val subprocess_env : unit -> string array
(** Convenience helper returning a full [Unix.environment ()]-compatible array
    with detected Homebrew paths prepended for child [dune]/[ocamlrun]
    processes. *)
