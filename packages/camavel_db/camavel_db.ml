module Dialect = Dialect
module Pool = Pool
module Tx = Tx
module Query_registry = Query_registry

let ensure_bytecode_shim () =
  Camavel_db_pg_bytecode_shim.Pg_bytecode_shim.ensure_linked ()

let () = ensure_bytecode_shim ()
