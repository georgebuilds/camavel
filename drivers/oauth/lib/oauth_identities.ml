(* MIT License. Takeover-safe OAuth identity storage and account linking. *)

type record = {
  id : string;
  user_id : Camavel_shared.Ids.User_id.t;
  provider : string;
  provider_user_id : string;
  email : string option;
  linked_at : string;
}

type linking_policy = Require_explicit_link | Auto_link_verified_only

type link_outcome =
  | Logged_in_existing_identity of Camavel_http.Session.Principal.t
  | Linked_to_current_user of Camavel_http.Session.Principal.t
  | Auto_linked_verified_user of Camavel_http.Session.Principal.t
  | Provisioned_new_user of Camavel_http.Session.Principal.t

type link_error =
  | Session_required
  | Unverified_email_link_blocked of { provider : string; email : string }
  | Account_exists_requires_login_to_link of { email : string }
  | Already_linked_to_another_user of { provider : string }
  | Missing_verified_email_for_registration of { provider : string }
  | Invalid_email of string

let pp_link_error fmt = function
  | Session_required ->
      Format.pp_print_string fmt
        "An authenticated session is required to link an OAuth identity"
  | Unverified_email_link_blocked { provider; email } ->
      Format.fprintf fmt "Refusing to link unverified email %S from provider %S"
        email provider
  | Account_exists_requires_login_to_link { email } ->
      Format.fprintf fmt
        "An account with email %S already exists; sign in first to link this \
         provider"
        email
  | Already_linked_to_another_user { provider } ->
      Format.fprintf fmt
        "This %s identity is already linked to another user account" provider
  | Missing_verified_email_for_registration { provider } ->
      Format.fprintf fmt
        "Provider %s did not return a verified email address for registration"
        provider
  | Invalid_email msg -> Format.fprintf fmt "Invalid email address: %s" msg

let locked_oauth_password_sentinel = "!oauth_locked"

module Migration = struct
  let postgres_sql =
    "CREATE TABLE oauth_identities (\n\
    \  id                UUID PRIMARY KEY,\n\
    \  user_id           UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,\n\
    \  provider          TEXT NOT NULL CHECK (length(provider) BETWEEN 1 AND \
     64),\n\
    \  provider_user_id  TEXT NOT NULL CHECK (length(provider_user_id) BETWEEN \
     1 AND 255),\n\
    \  email             TEXT,\n\
    \  linked_at         TIMESTAMPTZ NOT NULL DEFAULT now(),\n\
    \  CONSTRAINT uq_oauth_identities_provider_subject\n\
    \    UNIQUE (provider, provider_user_id)\n\
     );\n\n\
     CREATE INDEX idx_oauth_identities_user_id\n\
    \  ON oauth_identities (user_id);\n"

  let sqlite_sql =
    "CREATE TABLE oauth_identities (\n\
    \  id                TEXT PRIMARY KEY,\n\
    \  user_id           TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,\n\
    \  provider          TEXT NOT NULL CHECK (length(provider) BETWEEN 1 AND \
     64),\n\
    \  provider_user_id  TEXT NOT NULL CHECK (length(provider_user_id) BETWEEN \
     1 AND 255),\n\
    \  email             TEXT,\n\
    \  linked_at         TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', \
     'now')),\n\
    \  CONSTRAINT uq_oauth_identities_provider_subject\n\
    \    UNIQUE (provider, provider_user_id)\n\
     );\n\n\
     CREATE INDEX idx_oauth_identities_user_id\n\
    \  ON oauth_identities (user_id);\n"

  let source ~directory =
    Camavel_migrations.Migration_source.make ~namespace:"camavel_driver_oauth"
      ~directory ()
end

let identity_row_type =
  Caqti_type.(t6 string string string string (option string) string)

let user_row_type = Caqti_type.(t3 string string (option string))

let find_identity_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_identity_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? identity_row_type)
      @@ "SELECT id::text, user_id::text, provider, provider_user_id, email, \
          to_char(linked_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM oauth_identities WHERE \
          provider = ? AND provider_user_id = ?")

let find_identity_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_identity_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? identity_row_type)
      @@ "SELECT id, user_id, provider, provider_user_id, email, linked_at \
          FROM oauth_identities WHERE provider = ? AND provider_user_id = ?")

let list_for_user_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.list_for_user_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* identity_row_type)
      @@ "SELECT id::text, user_id::text, provider, provider_user_id, email, \
          to_char(linked_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM oauth_identities WHERE \
          user_id = ?::text::uuid ORDER BY linked_at ASC")

let list_for_user_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.list_for_user_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* identity_row_type)
      @@ "SELECT id, user_id, provider, provider_user_id, email, linked_at \
          FROM oauth_identities WHERE user_id = ? ORDER BY linked_at ASC")

let insert_identity_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.insert_identity_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string string string (option string) string)
      ->. Caqti_type.unit
      @@ "INSERT INTO oauth_identities (id, user_id, provider, \
          provider_user_id, email, linked_at) VALUES (?::text::uuid, \
          ?::text::uuid, ?, ?, ?, ?::text::timestamptz)")

let insert_identity_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.insert_identity_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string string string (option string) string)
      ->. Caqti_type.unit
      @@ "INSERT INTO oauth_identities (id, user_id, provider, \
          provider_user_id, email, linked_at) VALUES (?, ?, ?, ?, ?, ?)")

let unlink_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.unlink_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.string)
      @@ "DELETE FROM oauth_identities WHERE user_id = ?::text::uuid AND \
          provider = ? RETURNING id::text")

let unlink_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.unlink_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.string)
      @@ "DELETE FROM oauth_identities WHERE user_id = ? AND provider = ? \
          RETURNING id")

let find_user_by_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_user_by_id_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT id::text, email, to_char(email_verified_at AT TIME ZONE \
          'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM users WHERE id = \
          ?::text::uuid")

let find_user_by_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_user_by_id_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT id, email, email_verified_at FROM users WHERE id = ?")

let find_user_by_email_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_user_by_email_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT id::text, email, to_char(email_verified_at AT TIME ZONE \
          'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM users WHERE \
          lower(email) = ?")

let find_user_by_email_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.find_user_by_email_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? user_row_type)
      @@ "SELECT id, email, email_verified_at FROM users WHERE lower(email) = ?")

let insert_user_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_driver_oauth.Oauth_identities.insert_user_pg"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string (option string)) ->. Caqti_type.unit)
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?::text::uuid, ?, ?, ?::text::timestamptz)")

let insert_user_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_driver_oauth.Oauth_identities.insert_user_sqlite"
    ~module_path:"drivers/oauth/lib/oauth_identities.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string (option string)) ->. Caqti_type.unit)
      @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
          VALUES (?, ?, ?, ?)")

let ensure_registered () = ()

let record_of_row (id, uid_s, provider, provider_user_id, email, linked_at) =
  match Camavel_shared.Ids.User_id.of_string uid_s with
  | Ok user_id ->
      Some { id; user_id; provider; provider_user_id; email; linked_at }
  | Error _ -> None

let principal_of_user_row (uid_s, email, email_verified_at) =
  match Camavel_shared.Ids.User_id.of_string uid_s with
  | Ok user_id ->
      Some { Camavel_http.Session.Principal.user_id; email; email_verified_at }
  | Error _ -> None

let find_by_provider_subject pool ~provider ~provider_user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_identity_pg_req
    | Camavel_db.Dialect.Sqlite -> find_identity_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"oauth.find_by_subject" pool req
       (provider, provider_user_id))
    record_of_row

let list_for_user pool ~user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_for_user_pg_req
    | Camavel_db.Dialect.Sqlite -> list_for_user_sqlite_req
  in
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  Camavel_db.Query.On_pool.collect_list ~name:"oauth.list_for_user" pool req uid
  |> List.filter_map record_of_row

let unlink tx ~user_id ~provider =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> unlink_pg_req
    | Camavel_db.Dialect.Sqlite -> unlink_sqlite_req
  in
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  List.length
    (Camavel_db.Query.collect_list ~name:"oauth.unlink" tx req (uid, provider))

let rfc3339_now clock =
  let pt =
    Option.value ~default:Ptime.epoch (Ptime.of_float_s (Eio.Time.now clock))
  in
  Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let sign_in_session session principal =
  Camavel_http.Session.regenerate ~rotate_csrf:true session;
  Camavel_http.Session.set_principal session (Some principal)

let resolve_and_sign_in ~pool ~clock ~session ?(policy = Require_explicit_link)
    ?(allow_registration = true) ~new_user_id ~new_identity_id ~mode
    (profile : Oauth_client.profile) =
  match (mode, Camavel_http.Session.principal session) with
  | Oauth_client.Link_existing_account, None -> Error Session_required
  | Oauth_client.Link_existing_account, Some _ | Oauth_client.Login, _ -> (
      let now_str = rfc3339_now clock in
      let tx_res =
        Camavel_db.Tx.transaction pool (fun tx ->
            let is_pg =
              Camavel_db.Tx.dialect tx = Camavel_db.Dialect.Postgres
            in
            let find_id_req =
              if is_pg then find_identity_pg_req else find_identity_sqlite_req
            in
            let insert_id_req =
              if is_pg then insert_identity_pg_req
              else insert_identity_sqlite_req
            in
            let find_u_id_req =
              if is_pg then find_user_by_id_pg_req
              else find_user_by_id_sqlite_req
            in
            let find_u_email_req =
              if is_pg then find_user_by_email_pg_req
              else find_user_by_email_sqlite_req
            in
            let insert_u_req =
              if is_pg then insert_user_pg_req else insert_user_sqlite_req
            in
            let existing_identity =
              Option.bind
                (Camavel_db.Query.find_opt ~name:"oauth.tx.find_identity" tx
                   find_id_req
                   (profile.provider, profile.provider_user_id))
                record_of_row
            in
            match existing_identity with
            | Some rec_ -> (
                match (mode, Camavel_http.Session.principal session) with
                | Oauth_client.Link_existing_account, None ->
                    Error Session_required
                | Oauth_client.Link_existing_account, Some cur_p
                  when not
                         (Camavel_shared.Ids.User_id.equal cur_p.user_id
                            rec_.user_id) ->
                    Error
                      (Already_linked_to_another_user
                         { provider = profile.provider })
                | Oauth_client.Link_existing_account, Some _
                | Oauth_client.Login, _ -> (
                    let uid_str =
                      Camavel_shared.Ids.User_id.to_string rec_.user_id
                    in
                    match
                      Option.bind
                        (Camavel_db.Query.find_opt ~name:"oauth.tx.find_user_id"
                           tx find_u_id_req uid_str)
                        principal_of_user_row
                    with
                    | None ->
                        Error
                          (Already_linked_to_another_user
                             { provider = profile.provider })
                    | Some principal ->
                        let outcome =
                          match mode with
                          | Oauth_client.Link_existing_account ->
                              Linked_to_current_user principal
                          | Oauth_client.Login ->
                              Logged_in_existing_identity principal
                        in
                        Ok (outcome, principal)))
            | None -> (
                match (mode, Camavel_http.Session.principal session) with
                | Oauth_client.Link_existing_account, None ->
                    Error Session_required
                | Oauth_client.Link_existing_account, Some cur_p ->
                    let uid_str =
                      Camavel_shared.Ids.User_id.to_string cur_p.user_id
                    in
                    let norm_email =
                      Option.bind profile.email (fun em ->
                          Result.to_option
                            (Camavel.Auth.Email_norm.normalize em))
                    in
                    Camavel_db.Query.exec ~name:"oauth.tx.insert_identity" tx
                      insert_id_req
                      ( new_identity_id (),
                        uid_str,
                        profile.provider,
                        profile.provider_user_id,
                        norm_email,
                        now_str );
                    Ok (Linked_to_current_user cur_p, cur_p)
                | Oauth_client.Login, _ -> (
                    match profile.email with
                    | None ->
                        Error
                          (Missing_verified_email_for_registration
                             { provider = profile.provider })
                    | Some raw_email -> (
                        match Camavel.Auth.Email_norm.normalize raw_email with
                        | Error e ->
                            Error
                              (Invalid_email
                                 (Camavel.Auth.Email_norm.error_to_string e))
                        | Ok norm_email -> (
                            match
                              Option.bind
                                (Camavel_db.Query.find_opt
                                   ~name:"oauth.tx.find_user_email" tx
                                   find_u_email_req norm_email)
                                principal_of_user_row
                            with
                            | Some existing_user -> (
                                if not profile.email_verified then
                                  Error
                                    (Unverified_email_link_blocked
                                       {
                                         provider = profile.provider;
                                         email = norm_email;
                                       })
                                else
                                  match policy with
                                  | Require_explicit_link ->
                                      Error
                                        (Account_exists_requires_login_to_link
                                           { email = norm_email })
                                  | Auto_link_verified_only -> (
                                      match existing_user.email_verified_at with
                                      | None ->
                                          Error
                                            (Unverified_email_link_blocked
                                               {
                                                 provider = profile.provider;
                                                 email = norm_email;
                                               })
                                      | Some _ ->
                                          let uid_str =
                                            Camavel_shared.Ids.User_id.to_string
                                              existing_user.user_id
                                          in
                                          Camavel_db.Query.exec
                                            ~name:"oauth.tx.auto_link_identity"
                                            tx insert_id_req
                                            ( new_identity_id (),
                                              uid_str,
                                              profile.provider,
                                              profile.provider_user_id,
                                              Some norm_email,
                                              now_str );
                                          Ok
                                            ( Auto_linked_verified_user
                                                existing_user,
                                              existing_user )))
                            | None ->
                                if not allow_registration then
                                  Error
                                    (Account_exists_requires_login_to_link
                                       { email = norm_email })
                                else if not profile.email_verified then
                                  Error
                                    (Missing_verified_email_for_registration
                                       { provider = profile.provider })
                                else
                                  let uid = new_user_id () in
                                  let uid_str =
                                    Camavel_shared.Ids.User_id.to_string uid
                                  in
                                  Camavel_db.Query.exec
                                    ~name:"oauth.tx.insert_user" tx insert_u_req
                                    ( uid_str,
                                      norm_email,
                                      locked_oauth_password_sentinel,
                                      Some now_str );
                                  Camavel_db.Query.exec
                                    ~name:"oauth.tx.insert_identity" tx
                                    insert_id_req
                                    ( new_identity_id (),
                                      uid_str,
                                      profile.provider,
                                      profile.provider_user_id,
                                      Some norm_email,
                                      now_str );
                                  let principal :
                                      Camavel_http.Session.Principal.t =
                                    {
                                      user_id = uid;
                                      email = norm_email;
                                      email_verified_at = Some now_str;
                                    }
                                  in
                                  Ok (Provisioned_new_user principal, principal)
                            )))))
      in
      match tx_res with
      | Error _ as err -> err
      | Ok (outcome, principal) ->
          sign_in_session session principal;
          Ok outcome)
