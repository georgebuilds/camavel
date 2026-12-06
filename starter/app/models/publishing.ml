type post = {
  id : Starter_shared.Ids.Post_id.t;
  team_slug : Starter_shared.Ids.Team_slug.t;
  author_id : Starter_shared.Ids.User_id.t;
  slug : string;
  title : string;
  subtitle : string option;
  body : string;
  status : [ `Draft | `Published of string ];
  version : int32;
  created_at : string;
  updated_at : string;
}

let post_row_type =
  let open Caqti_type in
  t2
    (t6 string string string string string (option string))
    (t6 string string int32 (option string) string string)

let pg_select_cols =
  "id::text, team_slug, author_id::text, slug, title, subtitle, body, status, \
   version, to_char(published_at AT TIME ZONE 'UTC', \
   'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), to_char(created_at AT TIME ZONE \
   'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), to_char(updated_at AT TIME \
   ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')"

let sqlite_select_cols =
  "id, team_slug, author_id, slug, title, subtitle, body, status, version, \
   published_at, created_at, updated_at"

let decode_post
    ( (id_s, team_slug_s, author_id_s, slug, title, subtitle),
      (body, status_s, version, published_at, created_at, updated_at) ) =
  let ( let* ) = Result.bind in
  let res =
    let* id = Starter_shared.Ids.Post_id.of_string id_s in
    let* team_slug = Starter_shared.Ids.Team_slug.of_string team_slug_s in
    let* author_id = Starter_shared.Ids.User_id.of_string author_id_s in
    let* status =
      match (status_s, published_at) with
      | "draft", _ -> Ok `Draft
      | "published", Some ts -> Ok (`Published ts)
      | "published", None -> Ok (`Published updated_at)
      | other, _ -> Error ("Unknown post status: " ^ other)
    in
    Ok
      {
        id;
        team_slug;
        author_id;
        slug;
        title;
        subtitle;
        body;
        status;
        version;
        created_at;
        updated_at;
      }
  in
  match res with Ok p -> Some p | Error _ -> None

let find_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.find_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? post_row_type)
      @@ "SELECT " ^ pg_select_cols ^ " FROM posts WHERE id = ?::uuid")

let find_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.find_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? post_row_type)
      @@ "SELECT " ^ sqlite_select_cols ^ " FROM posts WHERE id = ?")

let list_posts_by_team_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.list_posts_by_team_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* post_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM posts WHERE team_slug = ? ORDER BY updated_at DESC, id DESC")

let list_posts_by_team_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.list_posts_by_team_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* post_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM posts WHERE team_slug = ? ORDER BY updated_at DESC, id DESC")

let find_by_team_slug_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.find_by_team_slug_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? post_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM posts WHERE team_slug = ? AND slug = ?")

let find_by_team_slug_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.find_by_team_slug_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? post_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM posts WHERE team_slug = ? AND slug = ?")

let create_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.create_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 string string string string string)
          (t4 (option string) string string (option string)))
      ->! post_row_type
      @@ "INSERT INTO posts (id, team_slug, author_id, slug, title, subtitle, \
          body, status, published_at) VALUES (?::uuid, ?, ?::uuid, ?, ?, ?, ?, \
          ?, ?::text::timestamptz) RETURNING " ^ pg_select_cols)

let create_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.create_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 string string string string string)
          (t4 (option string) string string (option string)))
      ->! post_row_type
      @@ "INSERT INTO posts (id, team_slug, author_id, slug, title, subtitle, \
          body, status, published_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?) \
          RETURNING " ^ sqlite_select_cols)

let update_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.update_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string (option string) string string int32)
      ->? post_row_type
      @@ "UPDATE posts SET slug = ?, title = ?, subtitle = ?, body = ?, \
          version = version + 1, updated_at = now() WHERE id = ?::uuid AND \
          version = ? RETURNING " ^ pg_select_cols)

let update_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.update_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string (option string) string string int32)
      ->? post_row_type
      @@ "UPDATE posts SET slug = ?, title = ?, subtitle = ?, body = ?, \
          version = version + 1, updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', \
          'now') WHERE id = ? AND version = ? RETURNING " ^ sqlite_select_cols)

let count_posts_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Starter_app.Models.Publishing.count_posts"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM posts")

module Scopes = struct
  let by_team team_slug =
    Camavel_db.Query.Scope.where "posts.team_slug = ?" Caqti_type.string
      (Starter_shared.Ids.Team_slug.to_string team_slug)

  let published_only =
    Camavel_db.Query.Scope.where_raw "posts.status = 'published'"

  let by_author user_id dialect =
    let pred =
      match dialect with
      | Camavel_db.Dialect.Postgres -> "posts.author_id = ?::uuid"
      | Camavel_db.Dialect.Sqlite -> "posts.author_id = ?"
    in
    Camavel_db.Query.Scope.where pred Caqti_type.string
      (Starter_shared.Ids.User_id.to_string user_id)

  let newest_first =
    Camavel_db.Query.Scope.empty
    |> Camavel_db.Query.Scope.order_by ~column:"posts.created_at"
         Camavel_db.Query.Scope.Desc
    |> Camavel_db.Query.Scope.order_by ~column:"posts.id"
         Camavel_db.Query.Scope.Desc
end

let find_post pool post_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_post_pg_req
    | Camavel_db.Dialect.Sqlite -> find_post_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"publishing.find_post" pool req
       (Starter_shared.Ids.Post_id.to_string post_id))
    decode_post

let find_post_tx tx post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_post_pg_req
    | Camavel_db.Dialect.Sqlite -> find_post_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"publishing.find_post_tx" tx req
       (Starter_shared.Ids.Post_id.to_string post_id))
    decode_post

let list_posts_by_team pool team_slug =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_posts_by_team_pg_req
    | Camavel_db.Dialect.Sqlite -> list_posts_by_team_sqlite_req
  in
  Camavel_db.Query.On_pool.collect_list ~name:"publishing.list_posts" pool req
    (Starter_shared.Ids.Team_slug.to_string team_slug)
  |> List.filter_map decode_post

let find_post_or_fail pool post_id =
  let raw_id = Starter_shared.Ids.Post_id.to_string post_id in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_post_pg_req
    | Camavel_db.Dialect.Sqlite -> find_post_sqlite_req
  in
  match
    Camavel_db.Query.On_pool.find_or_fail ~name:"publishing.find_post_or_fail"
      ~resource:"post" ~id:raw_id pool req raw_id
  with
  | Error _ as e -> e
  | Ok row -> (
      match decode_post row with
      | Some p -> Ok p
      | None ->
          Error (`Not_found { Camavel_db.Error.resource = "post"; id = raw_id })
      )

let find_by_team_and_slug_tx tx ~team_slug ~slug =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_by_team_slug_pg_req
    | Camavel_db.Dialect.Sqlite -> find_by_team_slug_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"publishing.find_by_team_and_slug_tx" tx
       req
       (Starter_shared.Ids.Team_slug.to_string team_slug, slug))
    decode_post

let select_cols_for_pool pool =
  match Camavel_db.Pool.dialect pool with
  | Camavel_db.Dialect.Postgres -> pg_select_cols
  | Camavel_db.Dialect.Sqlite -> sqlite_select_cols

let list_posts_offset ?(scope = Scopes.newest_first) ~page ~per_page pool =
  Camavel_db.Query.Page.paginate_offset ~name:"publishing.list_posts_offset"
    pool
    ~select_columns:(select_cols_for_pool pool)
    ~from_table:"posts" ~row_type:post_row_type ~decode:decode_post ~scope ~page
    ~per_page

let list_posts_keyset ?(scope = Camavel_db.Query.Scope.empty) ?after ~per_page
    pool =
  Camavel_db.Query.Page.paginate_keyset ~name:"publishing.list_posts_keyset"
    ~id_pg_cast:"uuid" ~sort_pg_cast:"text::timestamptz" pool
    ~select_columns:(select_cols_for_pool pool)
    ~from_table:"posts" ~sort_column:"created_at" ~id_column:"id"
    ~direction:Camavel_db.Query.Scope.Desc ~row_type:post_row_type
    ~decode:decode_post
    ~cursor_of_item:(fun p ->
      (p.created_at, Starter_shared.Ids.Post_id.to_string p.id))
    ~scope ~after ~per_page

let load_authors pool posts =
  Camavel_db.Query.Batch_loader.load_many
    ~key:(fun (p : post) -> p.author_id)
    ~key_id:Starter_shared.Ids.User_id.to_string
    ~fetch:(Accounts.load_by_ids pool)
    posts

let create_post_tx tx ~id ~team_slug ~author_id ~slug ~title ~subtitle ~body
    ~status =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> create_post_pg_req
    | Camavel_db.Dialect.Sqlite -> create_post_sqlite_req
  in
  let status_s, published_at =
    match status with
    | `Draft -> ("draft", None)
    | `Published ts -> ("published", Some ts)
  in
  Camavel_db.Tx.savepoint_on_unique tx
    ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
    ~constraint_:"posts_team_slug_key"
    (fun () -> `Duplicate_slug)
    (fun sp_tx ->
      let row =
        Camavel_db.Query.find ~name:"publishing.create_post" sp_tx req
          ( ( Starter_shared.Ids.Post_id.to_string id,
              Starter_shared.Ids.Team_slug.to_string team_slug,
              Starter_shared.Ids.User_id.to_string author_id,
              slug,
              title ),
            (subtitle, body, status_s, published_at) )
      in
      match decode_post row with
      | Some p -> Ok p
      | None -> failwith "Starter_app.Models.Publishing.create_post_tx: bad row")

let update_post_tx tx ~post_id ~expected_version ~slug ~title ~subtitle ~body =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> update_post_pg_req
    | Camavel_db.Dialect.Sqlite -> update_post_sqlite_req
  in
  let raw_id = Starter_shared.Ids.Post_id.to_string post_id in
  Camavel_db.Tx.savepoint_on_unique tx
    ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
    ~constraint_:"posts_team_slug_key"
    (fun () -> `Duplicate_slug)
    (fun sp_tx ->
      match
        Camavel_db.Query.find_opt ~name:"publishing.update_post" sp_tx req
          (slug, title, subtitle, body, raw_id, expected_version)
      with
      | Some row -> (
          match decode_post row with
          | Some updated -> Ok updated
          | None ->
              Error
                (`Not_found { Camavel_db.Error.resource = "post"; id = raw_id })
          )
      | None -> (
          match find_post_tx sp_tx post_id with
          | None ->
              Error
                (`Not_found { Camavel_db.Error.resource = "post"; id = raw_id })
          | Some _ -> Error `Version_conflict))

let ensure_registered () = ignore count_posts_req
