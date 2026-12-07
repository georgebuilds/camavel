(* MIT License. Dual-dialect SQLite 3 and PostgreSQL 16 Changelog model. *)

open Changelog_shared
module Patch_sql = Camavel_db.Patch_sql
module Ids = Camavel_shared.Ids

type channel = {
  id : Releases_contract.Channel_id.t;
  slug : string;
  name : string;
}

type channel_membership = {
  channel : channel;
  user_id : Ids.User_id.t;
  role : Releases_contract.channel_role;
}

type version_conflict = {
  expected_version : Ids.Int32_count.t;
  actual_version : Ids.Int32_count.t;
  latest : Releases_contract.release_dto;
}

type update_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

let must_ok label = function
  | Ok v -> v
  | Error msg ->
      failwith ("Changelog_app.Models.Changelog." ^ label ^ ": " ^ msg)

let new_channel_id ~clock () =
  must_ok "new_channel_id"
    (Releases_contract.Channel_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let new_release_id ~clock () =
  must_ok "new_release_id"
    (Releases_contract.Release_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let release_row_type =
  let open Caqti_type in
  t2
    (t6 string string string string string (option string))
    (t5 string string int64 int32 (option string))

let pg_release_cols =
  "r.id::text, r.channel_id::text, c.slug, r.semver_tag, r.title, \
   r.breaking_notes, r.highlights_md, r.state, r.view_count, r.version, \
   to_char(r.published_at AT TIME ZONE 'UTC', \
   'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"

let sqlite_release_cols =
  "r.id, r.channel_id, c.slug, r.semver_tag, r.title, r.breaking_notes, \
   r.highlights_md, r.state, r.view_count, r.version, r.published_at"

let decode_release
    ( (id_s, channel_id_s, channel_slug, semver_tag, title, breaking_notes),
      (highlights_md, state_s, view_count, version_i32, published_at) ) =
  let ( let* ) = Result.bind in
  match
    let* id = Releases_contract.Release_id.of_string id_s in
    let* channel_id = Releases_contract.Channel_id.of_string channel_id_s in
    let* state = Releases_contract.release_state_of_string state_s in
    let* version = Ids.Int32_count.of_int32 version_i32 in
    Ok
      {
        Releases_contract.id;
        channel_id;
        channel_slug;
        semver_tag;
        title;
        breaking_notes;
        highlights_md;
        state;
        view_count;
        version;
        published_at;
      }
  with
  | Ok dto -> Some dto
  | Error _ -> None

let create_channel_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.create_channel_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO release_channels (id, slug, name) VALUES (?::uuid, ?, ?) \
          ON CONFLICT (slug) DO NOTHING")

let create_channel_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.create_channel_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT OR IGNORE INTO release_channels (id, slug, name) VALUES (?, \
          ?, ?)")

let find_channel_by_slug_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.find_channel_by_slug_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t3 string string string))
      @@ "SELECT id::text, slug, name FROM release_channels WHERE slug = ?")

let find_channel_by_slug_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.find_channel_by_slug_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t3 string string string))
      @@ "SELECT id, slug, name FROM release_channels WHERE slug = ?")

let add_membership_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.add_membership_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO channel_memberships (channel_id, user_id, role) VALUES \
          (?::uuid, ?::uuid, ?) ON CONFLICT (channel_id, user_id) DO UPDATE \
          SET role = EXCLUDED.role")

let add_membership_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.add_membership_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO channel_memberships (channel_id, user_id, role) VALUES \
          (?, ?, ?) ON CONFLICT (channel_id, user_id) DO UPDATE SET role = \
          excluded.role")

let membership_row_type = Caqti_type.(t5 string string string string string)

let find_primary_membership_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.find_primary_membership_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? membership_row_type)
      @@ "SELECT c.id::text, c.slug, c.name, cm.user_id::text, cm.role FROM \
          channel_memberships cm JOIN release_channels c ON c.id = \
          cm.channel_id WHERE cm.user_id = ?::uuid ORDER BY cm.created_at ASC \
          LIMIT 1")

let find_primary_membership_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.find_primary_membership_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? membership_row_type)
      @@ "SELECT c.id, c.slug, c.name, cm.user_id, cm.role FROM \
          channel_memberships cm JOIN release_channels c ON c.id = \
          cm.channel_id WHERE cm.user_id = ? ORDER BY cm.created_at ASC LIMIT \
          1")

let find_membership_for_channel_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.find_membership_for_channel_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? membership_row_type)
      @@ "SELECT c.id::text, c.slug, c.name, cm.user_id::text, cm.role FROM \
          channel_memberships cm JOIN release_channels c ON c.id = \
          cm.channel_id WHERE cm.channel_id = ?::uuid AND cm.user_id = ?::uuid")

let find_membership_for_channel_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.find_membership_for_channel_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? membership_row_type)
      @@ "SELECT c.id, c.slug, c.name, cm.user_id, cm.role FROM \
          channel_memberships cm JOIN release_channels c ON c.id = \
          cm.channel_id WHERE cm.channel_id = ? AND cm.user_id = ?")

let list_releases_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.list_releases_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* release_row_type)
      @@ "SELECT " ^ pg_release_cols
      ^ " FROM releases r JOIN release_channels c ON c.id = r.channel_id WHERE \
         r.channel_id = ?::uuid ORDER BY r.created_at DESC, r.id DESC")

let list_releases_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.list_releases_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* release_row_type)
      @@ "SELECT " ^ sqlite_release_cols
      ^ " FROM releases r JOIN release_channels c ON c.id = r.channel_id WHERE \
         r.channel_id = ? ORDER BY r.created_at DESC, r.id DESC")

let find_release_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.find_release_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? release_row_type)
      @@ "SELECT " ^ pg_release_cols
      ^ " FROM releases r JOIN release_channels c ON c.id = r.channel_id WHERE \
         r.id = ?::uuid")

let find_release_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.find_release_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? release_row_type)
      @@ "SELECT " ^ sqlite_release_cols
      ^ " FROM releases r JOIN release_channels c ON c.id = r.channel_id WHERE \
         r.id = ?")

let create_release_param_type =
  let open Caqti_type in
  t2 (t4 string string string string) (t4 string (option string) string int64)

let create_release_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.create_release_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (create_release_param_type ->. Caqti_type.unit)
      @@ "INSERT INTO releases (id, channel_id, author_id, semver_tag, title, \
          breaking_notes, highlights_md, view_count) VALUES (?::uuid, ?::uuid, \
          ?::uuid, ?, ?, ?, ?, ?)")

let create_release_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.create_release_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (create_release_param_type ->. Caqti_type.unit)
      @@ "INSERT INTO releases (id, channel_id, author_id, semver_tag, title, \
          breaking_notes, highlights_md, view_count) VALUES (?, ?, ?, ?, ?, ?, \
          ?, ?)")

let update_release_pg_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.required_pg_caqti_type string))
    (t4 (option string) string string int32)

let update_release_sqlite_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.required_sqlite_caqti_type string))
    (t4 (option string) string string int32)

let update_release_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Changelog_app.Models.Changelog.update_release_pg"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (update_release_pg_param_type ->? Caqti_type.string)
      @@ "UPDATE releases SET title = CASE WHEN ?::bool THEN ? ELSE title END, \
          highlights_md = CASE WHEN ?::bool THEN ? ELSE highlights_md END, \
          breaking_notes = CASE ?::int4 WHEN 0 THEN breaking_notes WHEN 1 THEN \
          NULL ELSE ? END, state = CASE WHEN ?::bool THEN ? ELSE state END, \
          published_at = COALESCE(published_at, ?::text::timestamptz), version \
          = version + 1, updated_at = ?::text::timestamptz WHERE id = ?::uuid \
          AND version = ? RETURNING id::text")

let update_release_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Changelog_app.Models.Changelog.update_release_sqlite"
    ~module_path:"app/models/changelog.ml"
    Caqti_request.Infix.(
      (update_release_sqlite_param_type ->? Caqti_type.string)
      @@ "UPDATE releases SET title = CASE WHEN ? = 1 THEN ? ELSE title END, \
          highlights_md = CASE WHEN ? = 1 THEN ? ELSE highlights_md END, \
          breaking_notes = CASE ? WHEN 0 THEN breaking_notes WHEN 1 THEN NULL \
          ELSE ? END, state = CASE WHEN ? = 1 THEN ? ELSE state END, \
          published_at = COALESCE(published_at, ?), version = version + 1, \
          updated_at = ? WHERE id = ? AND version = ? RETURNING id")

let decode_membership (channel_id_s, slug, name, user_id_s, role_s) =
  let ( let* ) = Result.bind in
  match
    let* channel_id = Releases_contract.Channel_id.of_string channel_id_s in
    let* user_id = Ids.User_id.of_string user_id_s in
    let* role = Releases_contract.channel_role_of_string role_s in
    Ok { channel = { id = channel_id; slug; name }; user_id; role }
  with
  | Ok m -> Some m
  | Error _ -> None

let create_channel_tx tx ~id ~slug ~name =
  let ins_req, find_req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        (create_channel_pg_req, find_channel_by_slug_pg_req)
    | Camavel_db.Dialect.Sqlite ->
        (create_channel_sqlite_req, find_channel_by_slug_sqlite_req)
  in
  Camavel_db.Query.exec ~name:"changelog.create_channel" tx ins_req
    (Releases_contract.Channel_id.to_string id, slug, name);
  match
    Camavel_db.Query.find_opt ~name:"changelog.find_channel_by_slug" tx find_req
      slug
  with
  | Some (cid, s, n) ->
      {
        id = must_ok "channel_id" (Releases_contract.Channel_id.of_string cid);
        slug = s;
        name = n;
      }
  | None -> failwith "Changelog.create_channel_tx: failed to reload channel"

let add_membership_tx tx ~channel_id ~user_id ~role =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> add_membership_pg_req
    | Camavel_db.Dialect.Sqlite -> add_membership_sqlite_req
  in
  Camavel_db.Query.exec ~name:"changelog.add_membership" tx req
    ( Releases_contract.Channel_id.to_string channel_id,
      Ids.User_id.to_string user_id,
      Releases_contract.channel_role_to_string role )

let find_primary_membership pool user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_primary_membership_pg_req
    | Camavel_db.Dialect.Sqlite -> find_primary_membership_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"changelog.find_primary_membership"
       pool req
       (Ids.User_id.to_string user_id))
    decode_membership

let find_membership_for_channel pool ~channel_id ~user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_membership_for_channel_pg_req
    | Camavel_db.Dialect.Sqlite -> find_membership_for_channel_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt
       ~name:"changelog.find_membership_for_channel" pool req
       ( Releases_contract.Channel_id.to_string channel_id,
         Ids.User_id.to_string user_id ))
    decode_membership

let list_releases_for_channel pool channel_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_releases_pg_req
    | Camavel_db.Dialect.Sqlite -> list_releases_sqlite_req
  in
  Camavel_db.Query.On_pool.collect_list ~name:"changelog.list_releases" pool req
    (Releases_contract.Channel_id.to_string channel_id)
  |> List.filter_map decode_release

let find_release pool release_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_release_pg_req
    | Camavel_db.Dialect.Sqlite -> find_release_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"changelog.find_release" pool req
       (Releases_contract.Release_id.to_string release_id))
    decode_release

let find_release_tx tx release_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_release_pg_req
    | Camavel_db.Dialect.Sqlite -> find_release_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"changelog.find_release_tx" tx req
       (Releases_contract.Release_id.to_string release_id))
    decode_release

let create_release_tx tx ~id ~channel_id ~author_id
    ?(view_count = 9007199254740995L)
    (input : Releases_contract.create_release_input) =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> create_release_pg_req
    | Camavel_db.Dialect.Sqlite -> create_release_sqlite_req
  in
  Camavel.Validation.savepoint_on_unique_field tx
    ~sqlite_columns:[ "releases.channel_id"; "releases.semver_tag" ]
    ~constraint_:"releases_channel_semver_key" ~field:"semver_tag"
    ~message:"A release with this semver tag already exists in this channel."
    (fun sp_tx ->
      Camavel_db.Query.exec ~name:"changelog.create_release" sp_tx req
        ( ( Releases_contract.Release_id.to_string id,
            Releases_contract.Channel_id.to_string channel_id,
            Ids.User_id.to_string author_id,
            input.semver_tag ),
          (input.title, input.breaking_notes, input.highlights_md, view_count)
        );
      match find_release_tx sp_tx id with
      | Some dto -> Ok dto
      | None -> failwith "Changelog.create_release_tx: inserted row missing")

let update_release_tx tx ~now_iso ~release_id
    (input : Releases_contract.update_release_input) =
  let raw_id = Releases_contract.Release_id.to_string release_id in
  let expected_i32 = Ids.Int32_count.to_int32 input.version in
  let breaking_p =
    Patch_sql.encode_nullable (fun s -> s) input.breaking_notes
  in
  let published_at_opt =
    match input.state with
    | Camavel_shared.Patch.Set Releases_contract.Published -> Some now_iso
    | _ -> None
  in
  let ( let* ) = Result.bind in
  let updated_opt_res =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> (
        let encoded =
          let* title_p =
            Patch_sql.encode_required ~fallback:"" (fun s -> s) input.title
          in
          let* highlights_p =
            Patch_sql.encode_required ~fallback:""
              (fun s -> s)
              input.highlights_md
          in
          let* state_p =
            Patch_sql.encode_required ~fallback:"draft"
              Releases_contract.release_state_to_string input.state
          in
          Ok
            ( (title_p, highlights_p, breaking_p, state_p),
              (published_at_opt, now_iso, raw_id, expected_i32) )
        in
        match encoded with
        | Error `Cannot_clear_required -> Error `Cannot_clear_required
        | Ok params ->
            Ok
              (Camavel_db.Query.find_opt ~name:"changelog.update_release" tx
                 update_release_pg_req params))
    | Camavel_db.Dialect.Sqlite -> (
        let encoded =
          let* title_p =
            Patch_sql.encode_required_sqlite ~fallback:""
              (fun s -> s)
              input.title
          in
          let* highlights_p =
            Patch_sql.encode_required_sqlite ~fallback:""
              (fun s -> s)
              input.highlights_md
          in
          let* state_p =
            Patch_sql.encode_required_sqlite ~fallback:"draft"
              Releases_contract.release_state_to_string input.state
          in
          Ok
            ( (title_p, highlights_p, breaking_p, state_p),
              (published_at_opt, now_iso, raw_id, expected_i32) )
        in
        match encoded with
        | Error `Cannot_clear_required -> Error `Cannot_clear_required
        | Ok params ->
            Ok
              (Camavel_db.Query.find_opt ~name:"changelog.update_release" tx
                 update_release_sqlite_req params))
  in
  match updated_opt_res with
  | Error _ as err -> err
  | Ok (Some _) -> (
      match find_release_tx tx release_id with
      | Some dto -> Ok dto
      | None ->
          Error
            (`Not_found { Camavel_db.Error.resource = "release"; id = raw_id }))
  | Ok None -> (
      match find_release_tx tx release_id with
      | None ->
          Error
            (`Not_found { Camavel_db.Error.resource = "release"; id = raw_id })
      | Some latest ->
          Error
            (`Version_conflict
               {
                 expected_version = input.version;
                 actual_version = latest.version;
                 latest;
               }))

let ensure_registered () =
  ignore create_channel_pg_req;
  ignore create_channel_sqlite_req;
  ignore find_channel_by_slug_pg_req;
  ignore find_channel_by_slug_sqlite_req;
  ignore add_membership_pg_req;
  ignore add_membership_sqlite_req;
  ignore find_primary_membership_pg_req;
  ignore find_primary_membership_sqlite_req;
  ignore find_membership_for_channel_pg_req;
  ignore find_membership_for_channel_sqlite_req;
  ignore list_releases_pg_req;
  ignore list_releases_sqlite_req;
  ignore find_release_pg_req;
  ignore find_release_sqlite_req;
  ignore create_release_pg_req;
  ignore create_release_sqlite_req;
  ignore update_release_pg_req;
  ignore update_release_sqlite_req
