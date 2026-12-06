type seeded_summary = { users_ensured : int; posts_ensured : int }

val run : Camavel_db.Pool.t -> (seeded_summary, string) result
(** Idempotently ensures the reference development users and starter posts
    inside [Camavel_db.Tx.transaction] so repeated runs do not fail on unique
    constraints. *)
