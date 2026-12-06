module Db = Framework.Db

type user = {
  id : Shared.Ids.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
}

let to_principal (u : user) : Framework.Session.Principal.t =
  {
    user_id = u.id;
    email = u.email;
    email_verified_at = u.email_verified_at;
  }

let user_row_type = Caqti_type.(t4 string string string (option string))

let decode_user (id_s, email, password_hash, email_verified_at) =
  match Shared.Ids.User_id.of_string id_s with
  | Ok id -> Some { id; email; password_hash; email_verified_at }
  | Error _ -> None

let find_by_email_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Accounts.find_by_email_pg"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? user_row_type
      @@ "SELECT id::text, email, password_hash, \
                 to_char(email_verified_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') \
          FROM users WHERE email = ?")

let find_by_email_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Accounts.find_by_email_sqlite"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? user_row_type
      @@ "SELECT id, email, password_hash, email_verified_at FROM users WHERE email = ?")

let find_by_id_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Accounts.find_by_id_pg"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? user_row_type
      @@ "SELECT id::text, email, password_hash, \
                 to_char(email_verified_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') \
          FROM users WHERE id = ?::uuid")

let find_by_id_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Accounts.find_by_id_sqlite"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? user_row_type
      @@ "SELECT id, email, password_hash, email_verified_at FROM users WHERE id = ?")

let insert_user_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Accounts.insert_user_pg"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.(t4 string string string (option string)) ->. Caqti_type.unit
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?::uuid, ?, ?, ?::text::timestamptz)")

let insert_user_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Accounts.insert_user_sqlite"
    ~module_path:"app/models/accounts.ml"
    Caqti_request.Infix.(
      Caqti_type.(t4 string string string (option string)) ->. Caqti_type.unit
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?, ?, ?, ?)")

let find_by_email pool email =
  let req =
    match Db.Pool.dialect pool with
    | Db.Postgres -> find_by_email_pg_req
    | Db.Sqlite -> find_by_email_sqlite_req
  in
  Option.bind (Db.query_find_opt ~name:"accounts.find_by_email" pool req email) decode_user

let find_by_id pool id =
  let req =
    match Db.Pool.dialect pool with
    | Db.Postgres -> find_by_id_pg_req
    | Db.Sqlite -> find_by_id_sqlite_req
  in
  Option.bind
    (Db.query_find_opt ~name:"accounts.find_by_id" pool req (Shared.Ids.User_id.to_string id))
    decode_user

let create_user tx ~id ~email ~password_hash ~email_verified_at =
  let req =
    match Db.Tx.dialect tx with
    | Db.Postgres -> insert_user_pg_req
    | Db.Sqlite -> insert_user_sqlite_req
  in
  Db.exec ~name:"accounts.create_user" tx req
    (Shared.Ids.User_id.to_string id, email, password_hash, email_verified_at)
