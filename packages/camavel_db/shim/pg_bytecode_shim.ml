external install_shim : unit -> unit = "camavel_pg_bytecode_shim_init"

let ensure_linked () = install_shim ()
let () = ensure_linked ()
