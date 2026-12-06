(** Process-wide registry of application SQL queries inspected by
    [camavel db:check]. *)

(** {1 Types and operations} *)

type dialect_scope = [ `Both | `Postgres_only | `Sqlite_only ]

type entry =
  | Entry : {
      name : string;
      module_path : string;
      dialects : dialect_scope;
      request : ('a, 'b, 'm) Caqti_request.t;
    }
      -> entry

val register :
  ?dialects:dialect_scope ->
  name:string ->
  module_path:string ->
  ('a, 'b, 'm) Caqti_request.t ->
  ('a, 'b, 'm) Caqti_request.t

val all : unit -> entry list
val clear_for_test : unit -> unit
val restore_for_test : entry list -> unit
