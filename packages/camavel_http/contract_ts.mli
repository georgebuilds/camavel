(** Deterministic TypeScript contract and route helper generator reading reified
    [Camavel_shared.Contract.t] and [Camavel_shared.Route.t] values. *)

(** {1 Types and operations} *)

type manifest = {
  schema_version : int;
  files : (string * string) list;
  custom_fixtures_verified : int;
}

type error =
  | Drift of string list
  | Fixture_errors of Contract_yojson.fixture_error list
  | Route_errors of string list
  | Io_error of string

val generate :
  output_dir:string ->
  fixtures_dir:string ->
  check:bool ->
  contracts:Camavel_shared.Contract.any list ->
  routes:Camavel_shared.Route.Meta.t list ->
  (manifest, error) result
(** Emits deterministic [scalars.ts], [patch.ts], [types.ts], [routes.ts], and
    [manifest.json]. Validates [Route.Meta.validate_unique] and
    [Contract_yojson.verify_custom_fixtures] before writing or checking. When
    [check = true], does not write or touch disk. *)
