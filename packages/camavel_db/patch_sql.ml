module Patch = Camavel_shared.Patch

type 'a nullable_param = int32 * 'a option
type 'a required_param = bool * 'a

let encode_nullable to_sql = function
  | Patch.Keep -> (0l, None)
  | Patch.Clear -> (1l, None)
  | Patch.Set v -> (2l, Some (to_sql v))

let encode_required ~fallback to_sql = function
  | Patch.Keep -> Ok (false, fallback)
  | Patch.Clear -> Error `Cannot_clear_required
  | Patch.Set v -> Ok (true, to_sql v)

let encode_required_sqlite ~fallback to_sql = function
  | Patch.Keep -> Ok (0l, fallback)
  | Patch.Clear -> Error `Cannot_clear_required
  | Patch.Set v -> Ok (1l, to_sql v)

let nullable_caqti_type inner = Caqti_type.(t2 int32 (option inner))
let required_pg_caqti_type inner = Caqti_type.(t2 bool inner)
let required_sqlite_caqti_type inner = Caqti_type.(t2 int32 inner)
