(* MIT License. Starter Publishing model with 3-state Patch_sql updates and optimistic locking. *)

module Patch_sql = Camavel_db.Patch_sql

type post = Domain.Posts.post

type version_conflict = {
  expected_version : Starter_shared.Ids.Int32_count.t;
  actual_version : Starter_shared.Ids.Int32_count.t;
  latest : Domain.Posts.post;
}

type update_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Duplicate_slug
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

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

let decode_post_with_created
    ( (id_s, team_slug_s, author_id_s, slug_s, title_s, subtitle_opt),
      (body_s, status_s, version_i32, published_at, created_at, updated_at) ) =
  let ( let* ) = Result.bind in
  let res =
    let* id = Starter_shared.Ids.Post_id.of_string id_s in
    let* team_slug = Domain.Team_slug.parse team_slug_s in
    let* author_id = Starter_shared.Ids.User_id.of_string author_id_s in
    let* slug = Domain.Posts.Post_slug.parse slug_s in
    let* title = Domain.Posts.Post_title.parse title_s in
    let* subtitle =
      match subtitle_opt with
      | None -> Ok None
      | Some s -> Result.map Option.some (Domain.Posts.Post_subtitle.parse s)
    in
    let* body = Domain.Posts.Post_body.parse body_s in
    let* status =
      let pub_opt =
        match (status_s, published_at) with
        | "published", None -> Some updated_at
        | _, p -> p
      in
      Domain.Posts.Post_status.of_db ~status:status_s ~published_at:pub_opt
    in
    let* version = Starter_shared.Ids.Int32_count.of_int32 version_i32 in
    Ok
      ( {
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
        },
        created_at )
  in
  match res with Ok pair -> Some pair | Error _ -> None

let decode_post row = Option.map fst (decode_post_with_created row)

let find_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.find_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? post_row_type)
      @@ "SELECT " ^ pg_select_cols ^ " FROM posts WHERE id = ?::uuid")

let find_post_for_update_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.find_post_for_update_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? post_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM posts WHERE id = ?::uuid FOR UPDATE")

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
      (Caqti_type.(t2 string int) ->* post_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM posts WHERE team_slug = ? ORDER BY updated_at DESC, id DESC \
         LIMIT ?")

let list_posts_by_team_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.list_posts_by_team_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string int) ->* post_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM posts WHERE team_slug = ? ORDER BY updated_at DESC, id DESC \
         LIMIT ?")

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

let update_post_pg_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.required_pg_caqti_type string))
    (t3 string string int32)

let update_post_sqlite_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.required_sqlite_caqti_type string))
    (t3 string string int32)

let update_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.update_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (update_post_pg_param_type ->? post_row_type)
      @@ "UPDATE posts SET title = CASE WHEN ?::bool THEN ? ELSE title END, \
          slug = CASE WHEN ?::bool THEN ? ELSE slug END, subtitle = CASE \
          ?::int4 WHEN 0 THEN subtitle WHEN 1 THEN NULL ELSE ? END, body = \
          CASE WHEN ?::bool THEN ? ELSE body END, version = version + 1, \
          updated_at = ?::text::timestamptz WHERE id = ?::uuid AND version = ? \
          RETURNING " ^ pg_select_cols)

let update_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.update_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (update_post_sqlite_param_type ->? post_row_type)
      @@ "UPDATE posts SET title = CASE WHEN ? = 1 THEN ? ELSE title END, slug \
          = CASE WHEN ? = 1 THEN ? ELSE slug END, subtitle = CASE ? WHEN 0 \
          THEN subtitle WHEN 1 THEN NULL ELSE ? END, body = CASE WHEN ? = 1 \
          THEN ? ELSE body END, version = version + 1, updated_at = ? WHERE id \
          = ? AND version = ? RETURNING " ^ sqlite_select_cols)

let count_posts_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Starter_app.Models.Publishing.count_posts"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM posts")

let publish_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.publish_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? post_row_type)
      @@ "UPDATE posts SET status = 'published', published_at = \
          COALESCE(published_at, ?::text::timestamptz), version = version + 1, \
          updated_at = ?::text::timestamptz WHERE id = ?::uuid RETURNING "
      ^ pg_select_cols)

let publish_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.publish_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? post_row_type)
      @@ "UPDATE posts SET status = 'published', published_at = \
          COALESCE(published_at, ?), version = version + 1, updated_at = ? \
          WHERE id = ? RETURNING " ^ sqlite_select_cols)

let delete_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Publishing.delete_post_pg"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "DELETE FROM posts WHERE id = ?::uuid")

let delete_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Publishing.delete_post_sqlite"
    ~module_path:"starter/app/models/publishing.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "DELETE FROM posts WHERE id = ?")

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

let find_post_for_update_tx tx post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_post_for_update_pg_req
    | Camavel_db.Dialect.Sqlite -> find_post_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"publishing.find_post_for_update_tx" tx req
       (Starter_shared.Ids.Post_id.to_string post_id))
    decode_post

let list_posts_by_team ?limit pool team_slug =
  match limit with
  | Some n when n <= 0 -> []
  | _ ->
      let req =
        match Camavel_db.Pool.dialect pool with
        | Camavel_db.Dialect.Postgres -> list_posts_by_team_pg_req
        | Camavel_db.Dialect.Sqlite -> list_posts_by_team_sqlite_req
      in
      let sql_limit =
        match limit with Some n -> min n 2_147_483_647 | None -> 2_147_483_647
      in
      Camavel_db.Query.On_pool.collect_list ~name:"publishing.list_posts" pool
        req
        (Starter_shared.Ids.Team_slug.to_string team_slug, sql_limit)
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
  let raw_page =
    Camavel_db.Query.Page.paginate_keyset ~name:"publishing.list_posts_keyset"
      ~id_pg_cast:"uuid" ~sort_pg_cast:"text::timestamptz" pool
      ~select_columns:(select_cols_for_pool pool)
      ~from_table:"posts" ~sort_column:"created_at" ~id_column:"id"
      ~direction:Camavel_db.Query.Scope.Desc ~row_type:post_row_type
      ~decode:decode_post_with_created
      ~cursor_of_item:(fun (p, created_at) ->
        (created_at, Starter_shared.Ids.Post_id.to_string p.Domain.Posts.id))
      ~scope ~after ~per_page
  in
  { raw_page with items = List.map fst raw_page.items }

let load_authors pool posts =
  Camavel_db.Query.Batch_loader.load_many
    ~key:(fun (p : post) -> p.author_id)
    ~key_id:Starter_shared.Ids.User_id.to_string
    ~fetch:(Accounts.load_by_ids pool)
    posts

let create_post_tx tx ~now_iso ~id ~team_slug ~author_id
    (input : Domain.Posts.create_input) =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> create_post_pg_req
    | Camavel_db.Dialect.Sqlite -> create_post_sqlite_req
  in
  let status_s, published_at =
    if input.publish_now then ("published", Some now_iso) else ("draft", None)
  in
  Camavel.Validation.savepoint_on_unique_field tx
    ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
    ~constraint_:"posts_team_slug_key" ~field:"slug"
    ~message:"A post with this slug is already taken in this workspace."
    (fun sp_tx ->
      let row =
        Camavel_db.Query.find ~name:"publishing.create_post" sp_tx req
          ( ( Starter_shared.Ids.Post_id.to_string id,
              Domain.Team_slug.to_string team_slug,
              Starter_shared.Ids.User_id.to_string author_id,
              Domain.Posts.Post_slug.to_string input.slug,
              Domain.Posts.Post_title.to_string input.title ),
            ( Option.map Domain.Posts.Post_subtitle.to_string input.subtitle,
              Domain.Posts.Post_body.to_string input.body,
              status_s,
              published_at ) )
      in
      match decode_post row with
      | Some p -> Ok p
      | None -> failwith "Starter_app.Models.Publishing.create_post_tx: bad row")

let update_post_tx tx ~now_iso ~post_id (patch : Domain.Posts.validated_patch) =
  let raw_id = Starter_shared.Ids.Post_id.to_string post_id in
  let expected_i32 =
    Starter_shared.Ids.Int32_count.to_int32 patch.expected_version
  in
  let subtitle_p =
    Patch_sql.encode_nullable Domain.Posts.Post_subtitle.to_string
      patch.subtitle
  in
  let ( let* ) = Result.bind in
  match Camavel_db.Tx.dialect tx with
  | Camavel_db.Dialect.Postgres -> (
      let encoded =
        let* title_p =
          Patch_sql.encode_required ~fallback:""
            Domain.Posts.Post_title.to_string patch.title
        in
        let* slug_p =
          Patch_sql.encode_required ~fallback:""
            Domain.Posts.Post_slug.to_string patch.slug
        in
        let* body_p =
          Patch_sql.encode_required ~fallback:""
            Domain.Posts.Post_body.to_string patch.body
        in
        Ok
          ( (title_p, slug_p, subtitle_p, body_p),
            (now_iso, raw_id, expected_i32) )
      in
      match encoded with
      | Error `Cannot_clear_required -> Error `Cannot_clear_required
      | Ok params ->
          Camavel_db.Tx.savepoint_on_unique tx
            ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
            ~constraint_:"posts_team_slug_key"
            (fun () -> `Duplicate_slug)
            (fun sp_tx ->
              match
                Camavel_db.Query.find_opt ~name:"publishing.update_post" sp_tx
                  update_post_pg_req params
              with
              | Some row -> (
                  match decode_post row with
                  | Some updated -> Ok updated
                  | None ->
                      Error
                        (`Not_found
                           { Camavel_db.Error.resource = "post"; id = raw_id }))
              | None -> (
                  match find_post_tx sp_tx post_id with
                  | None ->
                      Error
                        (`Not_found
                           { Camavel_db.Error.resource = "post"; id = raw_id })
                  | Some latest ->
                      Error
                        (`Version_conflict
                           {
                             expected_version = patch.expected_version;
                             actual_version = latest.version;
                             latest;
                           }))))
  | Camavel_db.Dialect.Sqlite -> (
      let encoded =
        let* title_p =
          Patch_sql.encode_required_sqlite ~fallback:""
            Domain.Posts.Post_title.to_string patch.title
        in
        let* slug_p =
          Patch_sql.encode_required_sqlite ~fallback:""
            Domain.Posts.Post_slug.to_string patch.slug
        in
        let* body_p =
          Patch_sql.encode_required_sqlite ~fallback:""
            Domain.Posts.Post_body.to_string patch.body
        in
        Ok
          ( (title_p, slug_p, subtitle_p, body_p),
            (now_iso, raw_id, expected_i32) )
      in
      match encoded with
      | Error `Cannot_clear_required -> Error `Cannot_clear_required
      | Ok params ->
          Camavel_db.Tx.savepoint_on_unique tx
            ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
            ~constraint_:"posts_team_slug_key"
            (fun () -> `Duplicate_slug)
            (fun sp_tx ->
              match
                Camavel_db.Query.find_opt ~name:"publishing.update_post" sp_tx
                  update_post_sqlite_req params
              with
              | Some row -> (
                  match decode_post row with
                  | Some updated -> Ok updated
                  | None ->
                      Error
                        (`Not_found
                           { Camavel_db.Error.resource = "post"; id = raw_id }))
              | None -> (
                  match find_post_tx sp_tx post_id with
                  | None ->
                      Error
                        (`Not_found
                           { Camavel_db.Error.resource = "post"; id = raw_id })
                  | Some latest ->
                      Error
                        (`Version_conflict
                           {
                             expected_version = patch.expected_version;
                             actual_version = latest.version;
                             latest;
                           }))))

let publish_post_tx tx ~now_iso ~post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> publish_post_pg_req
    | Camavel_db.Dialect.Sqlite -> publish_post_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"publishing.publish_post" tx req
       (now_iso, now_iso, Starter_shared.Ids.Post_id.to_string post_id))
    decode_post

let delete_post_tx tx ~post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> delete_post_pg_req
    | Camavel_db.Dialect.Sqlite -> delete_post_sqlite_req
  in
  Camavel_db.Query.exec ~name:"publishing.delete_post" tx req
    (Starter_shared.Ids.Post_id.to_string post_id)

let ensure_registered () =
  ignore count_posts_req;
  ignore find_post_for_update_pg_req;
  ignore publish_post_pg_req;
  ignore publish_post_sqlite_req;
  ignore delete_post_pg_req;
  ignore delete_post_sqlite_req
