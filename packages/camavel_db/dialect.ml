type t = Postgres | Sqlite

let to_string = function Postgres -> "postgres" | Sqlite -> "sqlite"

let of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "postgres" | "postgresql" -> Ok Postgres
  | "sqlite" | "sqlite3" -> Ok Sqlite
  | other ->
      Error
        (Printf.sprintf
           "Unsupported database dialect %S (expected postgres or sqlite)" other)

let of_uri uri =
  match Uri.scheme uri |> Option.map String.lowercase_ascii with
  | Some ("postgres" | "postgresql") -> Ok Postgres
  | Some ("sqlite" | "sqlite3") -> Ok Sqlite
  | Some other -> Error ("Unsupported database URI scheme: " ^ other)
  | None -> Error "Database URI is missing a scheme"

let of_uri_exn uri =
  match of_uri uri with Ok d -> d | Error msg -> invalid_arg msg

let equal a b =
  match (a, b) with
  | Postgres, Postgres -> true
  | Sqlite, Sqlite -> true
  | _ -> false

let pp fmt t = Format.pp_print_string fmt (to_string t)
