(** Minimal [.env] file parser with line-numbered syntax diagnostics. *)

(** {1 Types and operations} *)

type parse_error = { line : int; key_hint : string option; reason : string }

val parse_string : string -> ((string * string) list, parse_error list) result
(** Parses KEY=VALUE pairs supporting comments ['#'], optional ['export ']
    prefixes, unquoted values with inline [' #'] comments stripped,
    single-quoted literals, and double-quoted escapes (newline, carriage return,
    tab, double quote, and backslash). Does not echo raw values inside
    [parse_error]. *)

val load_optional_file :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  path:string ->
  ((string * string) list, parse_error list) result
(** Returns [Ok []] when [path] does not exist, or parses its contents. *)

val pp_parse_error : Format.formatter -> parse_error -> unit
