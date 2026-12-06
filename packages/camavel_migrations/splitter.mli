(** Canonical newline normalization, SHA-256 hashing, [-- camavel:] header
    directive parsing, and lexical SQL statement splitting. *)

(** {1 Types and operations} *)

type tx_mode = Transactional | Non_transactional

val tx_mode_to_string : tx_mode -> string

val normalize_newlines : string -> string
(** Converts [\r\n] pairs to [\n] while preserving all other bytes verbatim. *)

val checksum_sha256 : string -> string
(** Normalizes [\r\n] to [\n] and returns the 64-char lowercase SHA-256 hex
    digest. *)

val parse_directives : path:string -> string -> (tx_mode, string) result
(** Scans leading blank and [--] comment lines for
    [-- camavel: transaction=false] or [-- camavel: transaction=true]. Rejects
    unknown [-- camavel:] keys, legacy [-- laravel-ml:] headers, or directives
    placed after the first SQL token. *)

val split_statements : string -> string list
(** Splits multi-statement SQL on top-level semicolons, preserving semicolons
    inside ['...'], [E'...'], ["..."], [$$...$$], [$tag$...$tag$], [--]
    comments, and nested [/* ... */] block comments, dropping comment-only
    segments. *)
