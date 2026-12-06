(** Deterministic [schemaVersion: 1] JSON envelope types and emitters shared
    across all [camavel] CLI subcommands. *)

(** {1 API} *)

val schema_version : int

type error_item = {
  code : string;
  message : string;
  details : Yojson.Safe.t option;
}

type envelope = {
  schema_version : int;
  ok : bool;
  command : string;
  data : Yojson.Safe.t;
  errors : error_item list;
}

val ok_envelope : command:string -> data:Yojson.Safe.t -> envelope

val error_envelope :
  command:string ->
  ?data:Yojson.Safe.t ->
  errors:error_item list ->
  unit ->
  envelope

val to_yojson : envelope -> Yojson.Safe.t
val to_string_deterministic : envelope -> string

val emit_stdout : envelope -> unit
(** Writes deterministic single-line JSON + newline to [stdout] and flushes. *)

val emit_stderr_lines : string list -> unit
(** Writes human diagnostic lines strictly to [stderr] and flushes. *)
