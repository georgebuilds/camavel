(** Constant-shape SQL parameter encoders for 3-state [Camavel_shared.Patch.t]
    partial updates and optimistic [version] locks. Keeping the SQL statement
    shape static allows [camavel db:check] ([PQprepare]) to verify every query
    against PostgreSQL 16 without dynamic SQL string concatenation. *)

(** {1 Types and operations} *)

type 'a nullable_param = int32 * 'a option
(** Encodes [Keep -> (0l, None)], [Clear -> (1l, None)], [Set v -> (2l, Some v)]
    for SQL [CASE ? WHEN 0 THEN col WHEN 1 THEN NULL ELSE ? END]. *)

type 'a required_param = bool * 'a
(** Encodes [Keep -> (false, fallback)] and [Set v -> (true, v)] for SQL
    [CASE WHEN ? THEN ? ELSE col END] (PostgreSQL) or integer [0 / 1] via
    [encode_required_sqlite] on SQLite 3. *)

val encode_nullable :
  ('d -> 'sql) -> 'd Camavel_shared.Patch.t -> 'sql nullable_param

val encode_required :
  fallback:'sql ->
  ('d -> 'sql) ->
  'd Camavel_shared.Patch.t ->
  ('sql required_param, [ `Cannot_clear_required ]) result

val encode_required_sqlite :
  fallback:'sql ->
  ('d -> 'sql) ->
  'd Camavel_shared.Patch.t ->
  (int32 * 'sql, [ `Cannot_clear_required ]) result

val nullable_caqti_type : 'a Caqti_type.t -> 'a nullable_param Caqti_type.t
val required_pg_caqti_type : 'a Caqti_type.t -> 'a required_param Caqti_type.t
val required_sqlite_caqti_type : 'a Caqti_type.t -> (int32 * 'a) Caqti_type.t
