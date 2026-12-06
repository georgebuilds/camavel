type registered =
  | Registered : _ Shared.Contract.t -> registered

type manifest = {
  schema_version : int;
  files : (string * string) list;
}

val generate :
  output_dir:string ->
  check:bool ->
  contracts:registered list ->
  routes:Shared.Route.Meta.t list ->
  (manifest, [ `Drift of string list | `Io_error of string ]) result
