val ensure_preloaded : unit -> unit
(** Preloads libargon2 with RTLD_GLOBAL so ctypes-foreign resolves Argon2
    symbols reliably in bytecode and native executables. *)
