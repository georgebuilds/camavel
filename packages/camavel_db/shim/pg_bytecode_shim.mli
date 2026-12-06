(** Internal ABI and linker shim; called automatically by
    [Camavel_db.ensure_bytecode_shim] and [Camavel.ensure_runtime_shims]. *)

(** {1 API} *)

val ensure_linked : unit -> unit
(** Forces linkage of the weak 6-argument PQsendQueryParams_stub_bc C wrapper
    ahead of upstream postgresql <= 5.4.0 bytecode stubs. *)
