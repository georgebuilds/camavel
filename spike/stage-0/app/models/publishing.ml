module Db = Framework.Db

let post_row_type =
  let open Caqti_type in
  t2
    (t6 string string string string string (option string))
    (t5 string string int32 (option string) string)

let decode_post
    ( (id_s, team_slug_s, author_id_s, slug, title_s, subtitle_opt),
      (body_s, status_s, version_i32, published_at, updated_at) ) =
  let ( let* ) = Result.bind in
  let res =
    let* id = Shared.Ids.Post_id.of_string id_s in
    let* team_slug = Shared.Ids.Team_slug.of_string team_slug_s in
    let* author_id = Shared.Ids.User_id.of_string author_id_s in
    let* title = Domain.Posts.Post_title.of_string title_s in
    let* subtitle =
      match subtitle_opt with
      | None -> Ok None
      | Some s -> Result.map Option.some (Domain.Posts.Post_subtitle.of_string s)
    in
    let* body = Domain.Posts.Post_body.of_string body_s in
    let* status = Domain.Posts.Post_status.of_db ~status:status_s ~published_at in
    let* version = Shared.Ids.Int32_count.of_int32 version_i32 in
    Ok
      {
        Domain.Posts.id;
        team_slug;
        author_id;
        slug;
        title;
        subtitle;
        body;
        status;
        version;
        updated_at;
      }
  in
  match res with
  | Ok p -> Some p
  | Error _ -> None

let list_posts_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Publishing.list_posts_pg"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.unit ->* post_row_type
      @@ "SELECT id::text, team_slug, author_id::text, slug, title, subtitle, \
                 body, status, version, \
                 to_char(published_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"'), \
                 to_char(updated_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') \
          FROM posts ORDER BY created_at DESC, id ASC")

let list_posts_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Publishing.list_posts_sqlite"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.unit ->* post_row_type
      @@ "SELECT id, team_slug, author_id, slug, title, subtitle, \
                 body, status, version, published_at, updated_at \
          FROM posts ORDER BY created_at DESC, id ASC")

let find_post_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Publishing.find_post_pg"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? post_row_type
      @@ "SELECT id::text, team_slug, author_id::text, slug, title, subtitle, \
                 body, status, version, \
                 to_char(published_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"'), \
                 to_char(updated_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') \
          FROM posts WHERE id = ?::uuid")

let find_post_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Publishing.find_post_sqlite"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? post_row_type
      @@ "SELECT id, team_slug, author_id, slug, title, subtitle, \
                 body, status, version, published_at, updated_at \
          FROM posts WHERE id = ?")

let create_post_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Publishing.create_post_pg"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 string string string string string)
          (t4 (option string) string string (option string)))
      ->. Caqti_type.unit
      @@ "INSERT INTO posts (id, team_slug, author_id, slug, title, subtitle, body, status, published_at) \
          VALUES (?::uuid, ?, ?::uuid, ?, ?, ?, ?, ?, ?::text::timestamptz)")

let create_post_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Publishing.create_post_sqlite"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 string string string string string)
          (t4 (option string) string string (option string)))
      ->. Caqti_type.unit
      @@ "INSERT INTO posts (id, team_slug, author_id, slug, title, subtitle, body, status, published_at) \
          VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)")

let update_post_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Models.Publishing.update_post_pg"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string (option string) string string int32) ->? post_row_type
      @@ "UPDATE posts \
          SET title = ?, subtitle = ?, body = ?, version = version + 1, updated_at = now() \
          WHERE id = ?::uuid AND version = ? \
          RETURNING id::text, team_slug, author_id::text, slug, title, subtitle, \
                    body, status, version, \
                    to_char(published_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"'), \
                    to_char(updated_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')")

let update_post_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Models.Publishing.update_post_sqlite"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string (option string) string string int32) ->? post_row_type
      @@ "UPDATE posts \
          SET title = ?, subtitle = ?, body = ?, version = version + 1, \
              updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
          WHERE id = ? AND version = ? \
          RETURNING id, team_slug, author_id, slug, title, subtitle, \
                    body, status, version, published_at, updated_at")

let count_posts_req =
  Db.Query_registry.register
    ~dialects:`Both
    ~name:"App.Models.Publishing.count_posts"
    ~module_path:"app/models/publishing.ml"
    Caqti_request.Infix.(
      Caqti_type.unit ->! Caqti_type.int64
      @@ "SELECT COUNT(*) FROM posts")

let list_posts pool =
  let req =
    match Db.Pool.dialect pool with
    | Db.Postgres -> list_posts_pg_req
    | Db.Sqlite -> list_posts_sqlite_req
  in
  Db.query_collect_list ~name:"publishing.list_posts" pool req ()
  |> List.filter_map decode_post

let count_posts tx =
  Int64.to_int (Db.find ~name:"publishing.count_posts" tx count_posts_req ())

let find_post pool post_id =
  let req =
    match Db.Pool.dialect pool with
    | Db.Postgres -> find_post_pg_req
    | Db.Sqlite -> find_post_sqlite_req
  in
  Option.bind
    (Db.query_find_opt ~name:"publishing.find_post" pool req
       (Shared.Ids.Post_id.to_string post_id))
    decode_post

let find_post_tx tx post_id =
  let req =
    match Db.Tx.dialect tx with
    | Db.Postgres -> find_post_pg_req
    | Db.Sqlite -> find_post_sqlite_req
  in
  Option.bind
    (Db.find_opt ~name:"publishing.find_post_tx" tx req
       (Shared.Ids.Post_id.to_string post_id))
    decode_post

let create_post_tx tx ~id ~team_slug ~author_id ~slug ~title ~subtitle ~body ~status
    ~published_at =
  let req =
    match Db.Tx.dialect tx with
    | Db.Postgres -> create_post_pg_req
    | Db.Sqlite -> create_post_sqlite_req
  in
  Db.exec ~name:"publishing.create_post" tx req
    ( ( Shared.Ids.Post_id.to_string id,
        Shared.Ids.Team_slug.to_string team_slug,
        Shared.Ids.User_id.to_string author_id,
        slug,
        title ),
      (subtitle, body, status, published_at) )

let update_post_tx tx ~post_id ~expected_version ~title ~subtitle ~body =
  let req =
    match Db.Tx.dialect tx with
    | Db.Postgres -> update_post_pg_req
    | Db.Sqlite -> update_post_sqlite_req
  in
  Db.on_unique ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
    ~constraint_:"posts_team_slug_key"
    (fun () -> `Duplicate_slug)
    (fun () ->
      match
        Db.find_opt ~name:"publishing.update_post" tx req
          ( title,
            subtitle,
            body,
            Shared.Ids.Post_id.to_string post_id,
            Shared.Ids.Int32_count.to_int32 expected_version )
      with
      | Some row -> (
          match decode_post row with
          | Some updated -> Ok updated
          | None -> Error `Not_found)
      | None -> (
          match find_post_tx tx post_id with
          | None -> Error `Not_found
          | Some _ -> Error `Version_conflict))
