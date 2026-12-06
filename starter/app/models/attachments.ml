(* MIT License. Starter Attachments model with Caqti 3 queries and Batch_loader. *)

open Starter_shared

type visibility = Policies.Attachment_policy.visibility = Private | Team

let visibility_to_string = Policies.Attachment_policy.visibility_to_string
let visibility_of_string = Policies.Attachment_policy.visibility_of_string

type record = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  storage_key : Camavel.Storage.Key.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : visibility;
  uploaded_by : Ids.User_id.t option;
  created_at : string;
}

type new_attachment = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  storage_key : Camavel.Storage.Key.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : visibility;
  uploaded_by : Ids.User_id.t;
}

let max_attachments_per_post = 20

let new_attachment_id () =
  let raw = Camavel.Storage.Key.to_string (Camavel.Storage.Key.generate ()) in
  let uuid =
    match List.rev (String.split_on_char '/' raw) with
    | last :: _ -> last
    | [] -> raw
  in
  match Ids.Attachment_id.of_string uuid with
  | Ok id -> id
  | Error msg ->
      failwith ("Starter_app.Models.Attachments.new_attachment_id: " ^ msg)

let attachment_row_type =
  let open Caqti_type in
  t2
    (t5 string string string string string)
    (t5 int64 string string (option string) string)

let pg_select_cols =
  "id::text, post_id::text, storage_key, original_filename, mime_type, \
   byte_size, sha256_hex, visibility, uploaded_by::text, to_char(created_at AT \
   TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')"

let sqlite_select_cols =
  "id, post_id, storage_key, original_filename, mime_type, byte_size, \
   sha256_hex, visibility, uploaded_by, created_at"

let decode_row
    ( (id_s, post_id_s, storage_key_s, original_filename, mime_type),
      (byte_size, sha256_hex, visibility_s, uploaded_by_opt, created_at) ) =
  let ( let* ) = Result.bind in
  let res =
    let* id = Ids.Attachment_id.of_string id_s in
    let* post_id = Ids.Post_id.of_string post_id_s in
    let* storage_key =
      match Camavel.Storage.Key.of_string storage_key_s with
      | Ok k -> Ok k
      | Error (`Invalid_key k) -> Error ("Invalid storage key: " ^ k)
    in
    let* visibility = visibility_of_string visibility_s in
    let* uploaded_by =
      match uploaded_by_opt with
      | None -> Ok None
      | Some u -> Result.map Option.some (Ids.User_id.of_string u)
    in
    Ok
      {
        id;
        post_id;
        storage_key;
        original_filename;
        mime_type;
        byte_size;
        sha256_hex;
        visibility;
        uploaded_by;
        created_at;
      }
  in
  match res with Ok r -> Some r | Error _ -> None

let list_for_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.list_for_post_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM post_attachments WHERE post_id = ?::uuid ORDER BY created_at \
         ASC, id ASC")

let list_for_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.list_for_post_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM post_attachments WHERE post_id = ? ORDER BY created_at ASC, id \
         ASC")

let batch_probe_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.batch_for_posts_probe_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM post_attachments WHERE post_id IN (?::uuid) ORDER BY created_at \
         ASC, id ASC")

let batch_probe_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.batch_for_posts_probe_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM post_attachments WHERE post_id IN (?) ORDER BY created_at ASC, \
         id ASC")

let find_for_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.find_for_post_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? attachment_row_type)
      @@ "SELECT " ^ pg_select_cols
      ^ " FROM post_attachments WHERE post_id = ?::uuid AND id = ?::uuid")

let find_for_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.find_for_post_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? attachment_row_type)
      @@ "SELECT " ^ sqlite_select_cols
      ^ " FROM post_attachments WHERE post_id = ? AND id = ?")

let count_for_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.count_for_post_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->! Caqti_type.int32)
      @@ "SELECT COUNT(*)::int4 FROM post_attachments WHERE post_id = ?::uuid")

let count_for_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.count_for_post_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->! Caqti_type.int32)
      @@ "SELECT COUNT(*) FROM post_attachments WHERE post_id = ?")

let insert_param_type =
  let open Caqti_type in
  t2
    (t5 string string string string string)
    (t5 int64 string string string string)

let insert_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.insert_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (insert_param_type ->! attachment_row_type)
      @@ "INSERT INTO post_attachments (id, post_id, storage_key, \
          original_filename, mime_type, byte_size, sha256_hex, visibility, \
          uploaded_by, created_at) VALUES (?::uuid, ?::uuid, ?, ?, ?, ?, ?, ?, \
          ?::uuid, ?::text::timestamptz) RETURNING " ^ pg_select_cols)

let insert_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.insert_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (insert_param_type ->! attachment_row_type)
      @@ "INSERT INTO post_attachments (id, post_id, storage_key, \
          original_filename, mime_type, byte_size, sha256_hex, visibility, \
          uploaded_by, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?) \
          RETURNING " ^ sqlite_select_cols)

let delete_by_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.delete_by_id_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "DELETE FROM post_attachments WHERE post_id = ?::uuid AND id = ?::uuid")

let delete_by_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.delete_by_id_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "DELETE FROM post_attachments WHERE post_id = ? AND id = ?")

let list_keys_for_post_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Models.Attachments.list_keys_for_post_pg"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "SELECT storage_key FROM post_attachments WHERE post_id = ?::uuid \
          ORDER BY created_at ASC, id ASC")

let list_keys_for_post_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Models.Attachments.list_keys_for_post_sqlite"
    ~module_path:"starter/app/models/attachments.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "SELECT storage_key FROM post_attachments WHERE post_id = ? ORDER BY \
          created_at ASC, id ASC")

let list_for_post pool post_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_for_post_pg_req
    | Camavel_db.Dialect.Sqlite -> list_for_post_sqlite_req
  in
  Camavel_db.Query.On_pool.collect_list ~name:"attachments.list_for_post" pool
    req
    (Ids.Post_id.to_string post_id)
  |> List.filter_map decode_row

let list_for_post_tx tx post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> list_for_post_pg_req
    | Camavel_db.Dialect.Sqlite -> list_for_post_sqlite_req
  in
  Camavel_db.Query.collect_list ~name:"attachments.list_for_post" tx req
    (Ids.Post_id.to_string post_id)
  |> List.filter_map decode_row

let batch_load_for_posts_tx tx (posts : Domain.Posts.post list) =
  let dialect = Camavel_db.Tx.dialect tx in
  let select_prefix, pg_elem_cast =
    match dialect with
    | Camavel_db.Dialect.Postgres ->
        ("SELECT " ^ pg_select_cols ^ " FROM post_attachments", Some "uuid")
    | Camavel_db.Dialect.Sqlite ->
        ("SELECT " ^ sqlite_select_cols ^ " FROM post_attachments", None)
  in
  let fetch ids =
    match
      Camavel_db.Query.Batch_loader.in_clause_request ?pg_elem_cast
        ~select_prefix ~in_column:"post_id"
        ~order_suffix:"ORDER BY created_at ASC, id ASC"
        ~row_type:attachment_row_type ids ()
    with
    | None -> []
    | Some (Camavel_db.Query.Batch_loader.In_clause (req, params)) ->
        Camavel_db.Query.collect_list ~name:"attachments.batch_load_for_posts"
          tx req params
        |> List.filter_map (fun row ->
            match decode_row row with
            | Some r -> Some (Ids.Post_id.to_string r.post_id, r)
            | None -> None)
  in
  Camavel_db.Query.Batch_loader.load_has_many ~chunk_size:500
    ~key:(fun (p : Domain.Posts.post) -> p.id)
    ~key_id:Ids.Post_id.to_string ~fetch posts

let find_for_post_or_fail_tx tx ~post_id ~attachment_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_for_post_pg_req
    | Camavel_db.Dialect.Sqlite -> find_for_post_sqlite_req
  in
  let raw_att_id = Ids.Attachment_id.to_string attachment_id in
  match
    Camavel_db.Query.find_or_fail ~name:"attachments.find_for_post"
      ~resource:"attachment" ~id:raw_att_id tx req
      (Ids.Post_id.to_string post_id, raw_att_id)
  with
  | Error _ as err -> err
  | Ok row -> (
      match decode_row row with
      | Some r -> Ok r
      | None ->
          Error
            (`Not_found
               { Camavel_db.Error.resource = "attachment"; id = raw_att_id }))

let count_for_post_tx tx post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> count_for_post_pg_req
    | Camavel_db.Dialect.Sqlite -> count_for_post_sqlite_req
  in
  Camavel_db.Query.find ~name:"attachments.count_for_post" tx req
    (Ids.Post_id.to_string post_id)
  |> Int32.to_int

let insert_tx tx (input : new_attachment) =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> insert_pg_req
    | Camavel_db.Dialect.Sqlite -> insert_sqlite_req
  in
  let now_iso = Domain.Posts.now_rfc3339_utc (Unix.gettimeofday ()) in
  let row =
    Camavel_db.Query.find ~name:"attachments.insert" tx req
      ( ( Ids.Attachment_id.to_string input.id,
          Ids.Post_id.to_string input.post_id,
          Camavel.Storage.Key.to_string input.storage_key,
          input.original_filename,
          input.mime_type ),
        ( input.byte_size,
          input.sha256_hex,
          visibility_to_string input.visibility,
          Ids.User_id.to_string input.uploaded_by,
          now_iso ) )
  in
  match decode_row row with
  | Some r -> r
  | None -> failwith "Starter_app.Models.Attachments.insert_tx: invalid row"

let delete_returning_key_tx tx ~post_id ~attachment_id =
  match find_for_post_or_fail_tx tx ~post_id ~attachment_id with
  | Error _ as err -> err
  | Ok existing ->
      let req =
        match Camavel_db.Tx.dialect tx with
        | Camavel_db.Dialect.Postgres -> delete_by_id_pg_req
        | Camavel_db.Dialect.Sqlite -> delete_by_id_sqlite_req
      in
      Camavel_db.Query.exec ~name:"attachments.delete_by_id" tx req
        ( Ids.Post_id.to_string post_id,
          Ids.Attachment_id.to_string attachment_id );
      Ok existing.storage_key

let list_keys_for_post_tx tx post_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> list_keys_for_post_pg_req
    | Camavel_db.Dialect.Sqlite -> list_keys_for_post_sqlite_req
  in
  Camavel_db.Query.collect_list ~name:"attachments.list_keys_for_post" tx req
    (Ids.Post_id.to_string post_id)
  |> List.filter_map (fun raw ->
      match Camavel.Storage.Key.of_string raw with
      | Ok k -> Some k
      | Error _ -> None)

let to_dto (r : record) : Posts_contract.attachment_dto =
  let visibility : Posts_contract.attachment_visibility_dto =
    match r.visibility with Private -> Private | Team -> Team
  in
  {
    id = r.id;
    post_id = r.post_id;
    original_filename = r.original_filename;
    mime_type = r.mime_type;
    byte_size = r.byte_size;
    sha256_hex = r.sha256_hex;
    visibility;
    uploaded_by = r.uploaded_by;
    download_url =
      Camavel_shared.Route.url Web_paths.post_attachments_download
        (r.post_id, r.id);
    delete_url =
      Camavel_shared.Route.url Web_paths.post_attachments_delete
        (r.post_id, r.id);
    created_at = r.created_at;
  }

let ensure_registered () =
  ignore list_for_post_pg_req;
  ignore list_for_post_sqlite_req;
  ignore batch_probe_pg_req;
  ignore batch_probe_sqlite_req;
  ignore find_for_post_pg_req;
  ignore find_for_post_sqlite_req;
  ignore count_for_post_pg_req;
  ignore count_for_post_sqlite_req;
  ignore insert_pg_req;
  ignore insert_sqlite_req;
  ignore delete_by_id_pg_req;
  ignore delete_by_id_sqlite_req;
  ignore list_keys_for_post_pg_req;
  ignore list_keys_for_post_sqlite_req
