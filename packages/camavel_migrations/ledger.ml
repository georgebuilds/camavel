type state = Applied | Failed_nontx

type row = {
  version : string;
  name : string;
  checksum_sha256 : string;
  state : state;
  execution_ms : int;
  applied_at : string;
}

let state_to_string = function
  | Applied -> "applied"
  | Failed_nontx -> "failed_nontx"

let state_of_string = function "failed_nontx" -> Failed_nontx | _ -> Applied

let bootstrap_sql = function
  | Camavel_db.Dialect.Postgres ->
      "CREATE TABLE IF NOT EXISTS schema_migrations ( version         TEXT \
       PRIMARY KEY, name            TEXT NOT NULL, checksum_sha256 TEXT NOT \
       NULL, state           TEXT NOT NULL CHECK (state IN ('applied', \
       'failed_nontx')), execution_ms    INTEGER NOT NULL DEFAULT 0 CHECK \
       (execution_ms >= 0), applied_at      TIMESTAMPTZ NOT NULL DEFAULT now() \
       )"
  | Camavel_db.Dialect.Sqlite ->
      "CREATE TABLE IF NOT EXISTS schema_migrations ( version         TEXT \
       PRIMARY KEY, name            TEXT NOT NULL, checksum_sha256 TEXT NOT \
       NULL, state           TEXT NOT NULL CHECK (state IN ('applied', \
       'failed_nontx')), execution_ms    INTEGER NOT NULL DEFAULT 0 CHECK \
       (execution_ms >= 0), applied_at      TEXT NOT NULL DEFAULT \
       (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) )"

let exists ~dialect (conn : Caqti_eio.connection) =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let sql =
    match dialect with
    | Camavel_db.Dialect.Postgres ->
        "SELECT table_name::text FROM information_schema.tables WHERE \
         table_schema = COALESCE(current_schema(), 'public') AND table_name = \
         'schema_migrations'"
    | Camavel_db.Dialect.Sqlite ->
        "SELECT name FROM sqlite_schema WHERE type = 'table' AND name = \
         'schema_migrations'"
  in
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->? Caqti_type.string)
      ~oneshot:true sql
  in
  match C.find_opt req () with
  | Ok opt -> Ok (Option.is_some opt)
  | Error err -> Error (Caqti_error.show err)

let ensure_table ~dialect (conn : Caqti_eio.connection) =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
      ~oneshot:true (bootstrap_sql dialect)
  in
  match C.exec req () with
  | Ok () -> Ok ()
  | Error err -> Error (Caqti_error.show err)

let list_rows ~dialect (conn : Caqti_eio.connection) =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let sql =
    match dialect with
    | Camavel_db.Dialect.Postgres ->
        "SELECT version, name, checksum_sha256, state, execution_ms, \
         to_char(applied_at AT TIME ZONE 'UTC', \
         'YYYY-MM-DD\"T\"HH24:MI:SS.MS\"Z\"') FROM schema_migrations ORDER BY \
         length(version) ASC, version ASC"
    | Camavel_db.Dialect.Sqlite ->
        "SELECT version, name, checksum_sha256, state, execution_ms, \
         applied_at FROM schema_migrations ORDER BY length(version) ASC, \
         version ASC"
  in
  let row_t = Caqti_type.(t6 string string string string int string) in
  let req = Caqti_request.Infix.(Caqti_type.unit ->* row_t) ~oneshot:true sql in
  match C.collect_list req () with
  | Error err -> Error (Caqti_error.show err)
  | Ok rows ->
      Ok
        (List.map
           (fun ( version,
                  name,
                  checksum_sha256,
                  state_s,
                  execution_ms,
                  applied_at ) ->
             {
               version;
               name;
               checksum_sha256;
               state = state_of_string state_s;
               execution_ms = max 0 execution_ms;
               applied_at;
             })
           rows)

let insert_row (conn : Caqti_eio.connection) ~version ~name ~checksum_sha256
    ~state ~execution_ms =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let param_t = Caqti_type.(t5 string string string string int) in
  let req =
    Caqti_request.Infix.(param_t ->. Caqti_type.unit)
      ~oneshot:true
      "INSERT INTO schema_migrations (version, name, checksum_sha256, state, \
       execution_ms) VALUES (?, ?, ?, ?, ?)"
  in
  match
    C.exec req
      (version, name, checksum_sha256, state_to_string state, max 0 execution_ms)
  with
  | Ok () -> Ok ()
  | Error err -> Error (Caqti_error.show err)

let mark_applied ~dialect (conn : Caqti_eio.connection) ~version ~execution_ms =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let sql =
    match dialect with
    | Camavel_db.Dialect.Postgres ->
        "UPDATE schema_migrations SET state = 'applied', execution_ms = ?, \
         applied_at = now() WHERE version = ?"
    | Camavel_db.Dialect.Sqlite ->
        "UPDATE schema_migrations SET state = 'applied', execution_ms = ?, \
         applied_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') WHERE version = ?"
  in
  let req =
    Caqti_request.Infix.(Caqti_type.(t2 int string) ->. Caqti_type.unit)
      ~oneshot:true sql
  in
  match C.exec req (max 0 execution_ms, version) with
  | Ok () -> Ok ()
  | Error err -> Error (Caqti_error.show err)

let delete_failed_nontx (conn : Caqti_eio.connection) ~version =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(Caqti_type.string ->. Caqti_type.unit)
      ~oneshot:true
      "DELETE FROM schema_migrations WHERE version = ? AND state = \
       'failed_nontx'"
  in
  match C.exec req version with
  | Ok () -> Ok ()
  | Error err -> Error (Caqti_error.show err)
