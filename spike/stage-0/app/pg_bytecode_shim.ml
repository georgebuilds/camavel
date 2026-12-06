(* Forces linkage of pg_bytecode_shim_stubs.c before postgresql_stubs so
   ocamlrun resolves the 6-argument PQsendQueryParams_stub_bc(value *argv, int argn)
   wrapper instead of postgresql 5.3.0's broken 6-parameter bytecode stub. *)
external install_shim : unit -> unit = "camavel_pg_bytecode_shim_init"

let () = install_shim ()
