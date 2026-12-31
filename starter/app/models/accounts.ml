type user = {
  id : Starter_shared.Ids.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
  created_at : string;
}

let user_row_type = Caqti_type.(t5 string string string (option string) string)

let decode_user (id_s, email, password_hash, email_verified_at, created_at) =
  match Starter_shared.Ids.User_id.of_string id_s with
  | Ok id -> Some { id; email; password_hash; email_verified_at; created_at }
  | Error _ -> None

let pg_select_cols =
  "id::text, email, password_hash, to_char(email_verified_at AT TIME ZONE \
   'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), to_char(created_at AT TIME \
   ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')"

let sqlite_select_cols =
  "id, email, password_hash, email_verified_at, created_at"

let find_by_email_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Accounts.find_by_email_pg"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT " ^ pg_select_cols ^ " FROM users WHERE email = ?")

let find_by_email_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Accounts.find_by_email_sqlite"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT " ^ sqlite_select_cols ^ " FROM users WHERE email = ?")

let find_by_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Accounts.find_by_id_pg"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT " ^ pg_select_cols ^ " FROM users WHERE id = ?::uuid")

let find_by_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Accounts.find_by_id_sqlite"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT " ^ sqlite_select_cols ^ " FROM users WHERE id = ?")

let insert_user_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Accounts.insert_user_pg"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string (option string)) ->! user_row_type)
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?::uuid, ?, ?, ?::text::timestamptz) RETURNING "
      ^ pg_select_cols)

let insert_user_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Accounts.insert_user_sqlite"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string (option string)) ->! user_row_type)
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?, ?, ?, ?) RETURNING " ^ sqlite_select_cols)

let update_password_hash_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Accounts.update_password_hash_pg"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE users SET password_hash = ? WHERE id = ?::text::uuid")

let update_password_hash_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Accounts.update_password_hash_sqlite"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE users SET password_hash = ? WHERE id = ?")

let rehash_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Accounts.rehash_pg"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "UPDATE users SET password_hash = ? WHERE id = ?::text::uuid AND \
          password_hash = ?")

let rehash_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Accounts.rehash_sqlite"
    ~module_path:"starter/app/models/accounts.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "UPDATE users SET password_hash = ? WHERE id = ? AND password_hash = ?")

let rehash tx ~user_id ~expected ~password_hash =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> rehash_pg_req
    | Camavel_db.Dialect.Sqlite -> rehash_sqlite_req
  in
  Camavel_db.Query.exec ~name:"accounts.rehash" tx req
    ( Camavel.Auth.Password.to_phc_string password_hash,
      Starter_shared.Ids.User_id.to_string user_id,
      expected )

let find_by_email pool email =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_by_email_pg_req
    | Camavel_db.Dialect.Sqlite -> find_by_email_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"accounts.find_by_email" pool req
       email)
    decode_user

let find_by_email_tx tx email =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_by_email_pg_req
    | Camavel_db.Dialect.Sqlite -> find_by_email_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"accounts.find_by_email_tx" tx req email)
    decode_user

let find_by_id pool id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_by_id_pg_req
    | Camavel_db.Dialect.Sqlite -> find_by_id_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"accounts.find_by_id" pool req
       (Starter_shared.Ids.User_id.to_string id))
    decode_user

let find_by_id_or_fail pool id =
  let raw_id = Starter_shared.Ids.User_id.to_string id in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_by_id_pg_req
    | Camavel_db.Dialect.Sqlite -> find_by_id_sqlite_req
  in
  match
    Camavel_db.Query.On_pool.find_or_fail ~name:"accounts.find_by_id_or_fail"
      ~resource:"user" ~id:raw_id pool req raw_id
  with
  | Error _ as e -> e
  | Ok row -> (
      match decode_user row with
      | Some u -> Ok u
      | None ->
          Error (`Not_found { Camavel_db.Error.resource = "user"; id = raw_id })
      )

let load_by_ids pool ids =
  let select_prefix =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> "SELECT " ^ pg_select_cols ^ " FROM users"
    | Camavel_db.Dialect.Sqlite ->
        "SELECT " ^ sqlite_select_cols ^ " FROM users"
  in
  match
    Camavel_db.Query.Batch_loader.in_clause_request ~pg_elem_cast:"uuid"
      ~select_prefix ~in_column:"id" ~row_type:user_row_type ids ()
  with
  | None -> []
  | Some (Camavel_db.Query.Batch_loader.In_clause (req, param)) ->
      Camavel_db.Query.On_pool.collect_list ~name:"accounts.load_by_ids" pool
        req param
      |> List.filter_map (fun row ->
          match decode_user row with
          | None -> None
          | Some u -> Some (Starter_shared.Ids.User_id.to_string u.id, u))

let create_user tx ~id ~email ~password_hash ~email_verified_at =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> insert_user_pg_req
    | Camavel_db.Dialect.Sqlite -> insert_user_sqlite_req
  in
  Camavel_db.Tx.savepoint_on_unique tx ~sqlite_columns:[ "users.email" ]
    ~constraint_:"users_email_key"
    (fun () -> `Email_taken)
    (fun sp_tx ->
      let row =
        Camavel_db.Query.find ~name:"accounts.create_user" sp_tx req
          ( Starter_shared.Ids.User_id.to_string id,
            email,
            password_hash,
            email_verified_at )
      in
      match decode_user row with
      | Some u -> Ok u
      | None -> failwith "Starter_app.Models.Accounts.create_user: invalid row")

let register_user_tx tx ~id ~email ~password_hash ?email_verified_at () =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> insert_user_pg_req
    | Camavel_db.Dialect.Sqlite -> insert_user_sqlite_req
  in
  Camavel.Validation.savepoint_on_unique_field tx
    ~sqlite_columns:[ "users.email" ] ~constraint_:"users_email_key"
    ~field:"email" ~message:"An account with this email already exists."
    (fun sp_tx ->
      let row =
        Camavel_db.Query.find ~name:"accounts.register_user" sp_tx req
          ( Starter_shared.Ids.User_id.to_string id,
            Domain.Email.to_string email,
            password_hash,
            email_verified_at )
      in
      match decode_user row with
      | Some u -> Ok u
      | None ->
          failwith "Starter_app.Models.Accounts.register_user_tx: invalid row")

let update_password_hash tx ~id ~password_hash =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> update_password_hash_pg_req
    | Camavel_db.Dialect.Sqlite -> update_password_hash_sqlite_req
  in
  Camavel_db.Query.exec ~name:"accounts.update_password_hash" tx req
    (password_hash, Starter_shared.Ids.User_id.to_string id)

let to_auth_record (u : user) : Camavel.Auth.account_record =
  {
    user_id = u.id;
    email = u.email;
    password_hash = u.password_hash;
    email_verified_at = u.email_verified_at;
  }

let auth_repository : Camavel.Auth.repository =
  {
    find_by_email =
      (fun pool email -> Option.map to_auth_record (find_by_email pool email));
    find_by_id =
      (fun pool uid -> Option.map to_auth_record (find_by_id pool uid));
    insert_user =
      (fun tx ~user_id ~email ~password_hash ->
        match
          create_user tx ~id:user_id ~email
            ~password_hash:(Camavel.Auth.Password.to_phc_string password_hash)
            ~email_verified_at:None
        with
        | Ok u -> Ok (to_auth_record u)
        | Error `Email_taken -> Error `Email_taken);
    update_password_hash =
      (fun tx ~user_id ~password_hash ->
        update_password_hash tx ~id:user_id
          ~password_hash:(Camavel.Auth.Password.to_phc_string password_hash));
  }

let ensure_registered () = ()
