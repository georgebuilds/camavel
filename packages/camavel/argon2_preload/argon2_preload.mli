(** Internal ABI and linker shim; called automatically by
    [Camavel.ensure_runtime_shims] to preload [libargon2] with [RTLD_GLOBAL]. *)

(** {1 API} *)

val ensure_preloaded : unit -> unit
(** Preloads libargon2 with RTLD_GLOBAL so ctypes-foreign resolves Argon2
    symbols reliably in bytecode and native executables. *)
