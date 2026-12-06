type t = Postgres | Sqlite

let of_uri uri =
  match Uri.scheme uri |> Option.map String.lowercase_ascii with
  | Some ("postgres" | "postgresql") -> Ok Postgres
  | Some ("sqlite" | "sqlite3") -> Ok Sqlite
  | Some other -> Error ("Unsupported database URI scheme: " ^ other)
  | None -> Error "Database URI is missing a scheme"

let to_string = function Postgres -> "postgres" | Sqlite -> "sqlite"

let equal a b =
  match (a, b) with
  | Postgres, Postgres -> true
  | Sqlite, Sqlite -> true
  | _ -> false
