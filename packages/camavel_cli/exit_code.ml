type t =
  | Ok
  | Validation_failed
  | Usage_error
  | Config_error
  | Runtime_io_error
  | Drift_or_query_mismatch

let to_int = function
  | Ok -> 0
  | Validation_failed -> 1
  | Usage_error -> 2
  | Config_error -> 3
  | Runtime_io_error -> 4
  | Drift_or_query_mismatch -> 5

let of_int = function
  | 0 -> Ok
  | 1 -> Validation_failed
  | 2 -> Usage_error
  | 3 -> Config_error
  | 4 -> Runtime_io_error
  | 5 -> Drift_or_query_mismatch
  | _ -> Runtime_io_error

let default_error_code = function
  | Ok -> ""
  | Validation_failed -> "validation_failed"
  | Usage_error -> "cli_usage_error"
  | Config_error -> "config_error"
  | Runtime_io_error -> "runtime_io_error"
  | Drift_or_query_mismatch -> "drift_detected"
