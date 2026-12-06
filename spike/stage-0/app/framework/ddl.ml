type col_type =
  | Uuid
  | Text
  | Bigint
  | Int32
  | Bool
  | Timestamptz
  | Jsonb
  | Bigserial

type on_delete =
  | Restrict
  | Cascade
  | Set_null

type col_constraint =
  | Primary_key
  | Not_null
  | Unique
  | Default_int of int
  | Default_text of string
  | Default_now
  | Default_raw of { postgres : string; sqlite : string }
  | Check of { name : string; postgres_expr : string; sqlite_expr : string }
  | References of { table : string; column : string; on_delete : on_delete }

type column_def = {
  col_name : string;
  col_type : col_type;
  constraints : col_constraint list;
}

type table_constraint =
  | Unique_cols of { name : string; columns : string list }
  | Table_check of { name : string; postgres_expr : string; sqlite_expr : string }

type index_order =
  | Asc
  | Desc

type op =
  | Create_table of {
      table : string;
      columns : column_def list;
      table_constraints : table_constraint list;
    }
  | Add_column of { table : string; column : column_def }
  | Create_index of {
      name : string;
      table : string;
      columns : (string * index_order) list;
      unique : bool;
      concurrently : bool;
    }
  | Drop_index of { name : string; concurrently : bool }
  | Raw_sql of { postgres : string; sqlite : string }

type migration = {
  version : string;
  name : string;
  tx_mode : Migrations.tx_mode;
  ops : op list;
}

let col ?(constraints = []) col_name col_type =
  { col_name; col_type; constraints }

let create_table ?(table_constraints = []) table columns =
  Create_table { table; columns; table_constraints }

let add_column ~table column = Add_column { table; column }

let create_index ?(unique = false) ?(concurrently = false) ~name ~table columns
    =
  Create_index { name; table; columns; unique; concurrently }

let drop_index ?(concurrently = false) name = Drop_index { name; concurrently }

let raw_sql ~postgres ~sqlite = Raw_sql { postgres; sqlite }

let escape_sql_string s =
  String.split_on_char '\'' s |> String.concat "''"

let render_col_type ~dialect = function
  | Uuid -> (
      match dialect with
      | Migrations.Postgres -> "UUID"
      | Migrations.Sqlite -> "TEXT")
  | Text -> "TEXT"
  | Bigint -> (
      match dialect with
      | Migrations.Postgres -> "BIGINT"
      | Migrations.Sqlite -> "INTEGER")
  | Int32 -> "INTEGER"
  | Bool -> (
      match dialect with
      | Migrations.Postgres -> "BOOLEAN"
      | Migrations.Sqlite -> "INTEGER")
  | Timestamptz -> (
      match dialect with
      | Migrations.Postgres -> "TIMESTAMPTZ"
      | Migrations.Sqlite -> "TEXT")
  | Jsonb -> (
      match dialect with
      | Migrations.Postgres -> "JSONB"
      | Migrations.Sqlite -> "TEXT")
  | Bigserial -> (
      match dialect with
      | Migrations.Postgres -> "BIGSERIAL"
      | Migrations.Sqlite -> "INTEGER")

let render_on_delete = function
  | Restrict -> "RESTRICT"
  | Cascade -> "CASCADE"
  | Set_null -> "SET NULL"

let render_col_constraint ~dialect ~table ~col_name ~is_bigserial = function
  | Primary_key -> (
      match dialect, is_bigserial with
      | Migrations.Sqlite, true -> "PRIMARY KEY AUTOINCREMENT"
      | _ -> "PRIMARY KEY")
  | Not_null -> "NOT NULL"
  | Unique -> (
      match dialect with
      | Migrations.Postgres ->
          Printf.sprintf "CONSTRAINT %s_%s_key UNIQUE" table col_name
      | Migrations.Sqlite -> "UNIQUE")
  | Default_int n -> Printf.sprintf "DEFAULT %d" n
  | Default_text s -> Printf.sprintf "DEFAULT '%s'" (escape_sql_string s)
  | Default_now -> (
      match dialect with
      | Migrations.Postgres -> "DEFAULT now()"
      | Migrations.Sqlite ->
          "DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))")
  | Default_raw { postgres; sqlite } -> (
      let expr =
        match dialect with
        | Migrations.Postgres -> postgres
        | Migrations.Sqlite -> sqlite
      in
      "DEFAULT " ^ expr)
  | Check { name; postgres_expr; sqlite_expr } ->
      let expr =
        match dialect with
        | Migrations.Postgres -> postgres_expr
        | Migrations.Sqlite -> sqlite_expr
      in
      if name = "" then
        Printf.sprintf "CHECK (%s)" expr
      else
        Printf.sprintf "CONSTRAINT %s CHECK (%s)" name expr
  | References { table = ref_table; column = ref_col; on_delete } ->
      Printf.sprintf "REFERENCES %s(%s) ON DELETE %s" ref_table ref_col
        (render_on_delete on_delete)

let render_column_def ~dialect ~table (c : column_def) =
  let is_bigserial = c.col_type = Bigserial in
  let type_sql = render_col_type ~dialect c.col_type in
  let base_constraints =
    List.map
      (render_col_constraint ~dialect ~table ~col_name:c.col_name ~is_bigserial)
      c.constraints
  in
  let extra_constraints =
    match dialect, c.col_type with
    | Migrations.Sqlite, Jsonb ->
        [ Printf.sprintf "CHECK (json_valid(%s))" c.col_name ]
    | _ -> []
  in
  let parts = (c.col_name :: type_sql :: base_constraints) @ extra_constraints in
  String.concat " " parts

let render_table_constraint ~dialect = function
  | Unique_cols { name; columns } ->
      Printf.sprintf "CONSTRAINT %s UNIQUE (%s)" name
        (String.concat ", " columns)
  | Table_check { name; postgres_expr; sqlite_expr } ->
      let expr =
        match dialect with
        | Migrations.Postgres -> postgres_expr
        | Migrations.Sqlite -> sqlite_expr
      in
      if name = "" then
        Printf.sprintf "CHECK (%s)" expr
      else
        Printf.sprintf "CONSTRAINT %s CHECK (%s)" name expr

let render_op ~dialect = function
  | Create_table { table; columns; table_constraints } ->
      let col_lines =
        List.map (fun c -> "  " ^ render_column_def ~dialect ~table c) columns
      in
      let tc_lines =
        List.map
          (fun tc -> "  " ^ render_table_constraint ~dialect tc)
          table_constraints
      in
      let body = String.concat ",\n" (col_lines @ tc_lines) in
      Some (Printf.sprintf "CREATE TABLE %s (\n%s\n);" table body)
  | Add_column { table; column } ->
      Some
        (Printf.sprintf "ALTER TABLE %s ADD COLUMN %s;" table
           (render_column_def ~dialect ~table column))
  | Create_index { name; table; columns; unique; concurrently } ->
      let uniq_kw = if unique then "UNIQUE " else "" in
      let conc_kw =
        match dialect, concurrently with
        | Migrations.Postgres, true -> "CONCURRENTLY "
        | _ -> ""
      in
      let cols_sql =
        List.map
          (fun (cname, ord) ->
            match ord with
            | Asc -> cname
            | Desc -> cname ^ " DESC")
          columns
        |> String.concat ", "
      in
      Some
        (Printf.sprintf "CREATE %sINDEX %s%s ON %s (%s);" uniq_kw conc_kw name
           table cols_sql)
  | Drop_index { name; concurrently } ->
      let conc_kw =
        match dialect, concurrently with
        | Migrations.Postgres, true -> "CONCURRENTLY "
        | _ -> ""
      in
      Some (Printf.sprintf "DROP INDEX %s%s;" conc_kw name)
  | Raw_sql { postgres; sqlite } ->
      let s =
        String.trim
          (match dialect with
           | Migrations.Postgres -> postgres
           | Migrations.Sqlite -> sqlite)
      in
      if s = "" then None else Some s

let render ~dialect (m : migration) =
  let header =
    match m.tx_mode with
    | Migrations.Transactional -> []
    | Migrations.Non_transactional -> [ "-- laravel-ml: transaction=false" ]
  in
  let rendered_ops = List.filter_map (render_op ~dialect) m.ops in
  String.concat "\n\n" (header @ rendered_ops) ^ "\n"

let to_migration_file ~dialect (m : migration) : Migrations.migration_file =
  let sql = render ~dialect m in
  let checksum_sha256 = Migrations.normalize_and_checksum sql in
  {
    version = m.version;
    name = m.name;
    path = Printf.sprintf "ddl:%s_%s" m.version m.name;
    dialect_override = Some dialect;
    tx_mode = m.tx_mode;
    sql;
    checksum_sha256;
  }

let m0001_create_accounts_and_sessions : migration =
  {
    version = "0001";
    name = "create_accounts_and_sessions";
    tx_mode = Migrations.Transactional;
    ops =
      [
        create_table "users"
          [
            col "id" Uuid ~constraints:[ Primary_key ];
            col "email" Text ~constraints:[ Not_null; Unique ];
            col "password_hash" Text ~constraints:[ Not_null ];
            col "email_verified_at" Timestamptz;
            col "created_at" Timestamptz ~constraints:[ Not_null; Default_now ];
          ];
        create_table "sessions"
          [
            col "id" Text ~constraints:[ Primary_key ];
            col "user_id" Uuid
              ~constraints:
                [ References { table = "users"; column = "id"; on_delete = Cascade } ];
            col "csrf_secret" Text ~constraints:[ Not_null ];
            col "payload" Jsonb
              ~constraints:
                [
                  Not_null;
                  Default_raw { postgres = "'{}'::jsonb"; sqlite = "'{}'" };
                ];
            col "last_active_at" Timestamptz
              ~constraints:[ Not_null; Default_now ];
            col "expires_at" Timestamptz ~constraints:[ Not_null ];
          ];
        create_index ~name:"idx_sessions_user_id" ~table:"sessions"
          [ "user_id", Asc ];
        create_index ~name:"idx_sessions_expires_at" ~table:"sessions"
          [ "expires_at", Asc ];
      ];
  }

let m0002_create_posts : migration =
  {
    version = "0002";
    name = "create_posts";
    tx_mode = Migrations.Transactional;
    ops =
      [
        create_table "posts"
          ~table_constraints:
            [
              Unique_cols
                { name = "posts_team_slug_key"; columns = [ "team_slug"; "slug" ] };
            ]
          [
            col "id" Uuid ~constraints:[ Primary_key ];
            col "team_slug" Text ~constraints:[ Not_null ];
            col "author_id" Uuid
              ~constraints:
                [
                  Not_null;
                  References
                    { table = "users"; column = "id"; on_delete = Restrict };
                ];
            col "slug" Text ~constraints:[ Not_null ];
            col "title" Text ~constraints:[ Not_null ];
            col "body" Text ~constraints:[ Not_null ];
            col "status" Text
              ~constraints:
                [
                  Not_null;
                  Default_text "draft";
                  Check
                    {
                      name = "";
                      postgres_expr = "status IN ('draft', 'published')";
                      sqlite_expr = "status IN ('draft', 'published')";
                    };
                ];
            col "version" Int32
              ~constraints:
                [
                  Not_null;
                  Default_int 1;
                  Check
                    {
                      name = "";
                      postgres_expr = "version >= 1";
                      sqlite_expr = "version >= 1";
                    };
                ];
            col "published_at" Timestamptz;
            col "created_at" Timestamptz ~constraints:[ Not_null; Default_now ];
            col "updated_at" Timestamptz ~constraints:[ Not_null; Default_now ];
          ];
        create_index ~name:"idx_posts_author_id" ~table:"posts"
          [ "author_id", Asc ];
        create_index ~name:"idx_posts_team_status_created" ~table:"posts"
          [ "team_slug", Asc; "status", Asc; "created_at", Desc ];
      ];
  }

let m0003_create_jobs : migration =
  {
    version = "0003";
    name = "create_jobs";
    tx_mode = Migrations.Transactional;
    ops =
      [
        create_table "jobs"
          [
            col "id" Bigserial ~constraints:[ Primary_key ];
            col "queue" Text ~constraints:[ Not_null; Default_text "default" ];
            col "job_name" Text ~constraints:[ Not_null ];
            col "payload_version" Int32
              ~constraints:
                [
                  Not_null;
                  Default_int 1;
                  Check
                    {
                      name = "";
                      postgres_expr = "payload_version >= 1";
                      sqlite_expr = "payload_version >= 1";
                    };
                ];
            col "payload" Jsonb ~constraints:[ Not_null ];
            col "attempts" Int32
              ~constraints:
                [
                  Not_null;
                  Default_int 0;
                  Check
                    {
                      name = "";
                      postgres_expr = "attempts >= 0";
                      sqlite_expr = "attempts >= 0";
                    };
                ];
            col "max_attempts" Int32
              ~constraints:
                [
                  Not_null;
                  Default_int 5;
                  Check
                    {
                      name = "";
                      postgres_expr = "max_attempts >= 1";
                      sqlite_expr = "max_attempts >= 1";
                    };
                ];
            col "available_at" Timestamptz
              ~constraints:[ Not_null; Default_now ];
            col "leased_until" Timestamptz;
            col "leased_by" Text;
            col "created_at" Timestamptz ~constraints:[ Not_null; Default_now ];
          ];
        create_index ~name:"jobs_queue_avail_lease_idx" ~table:"jobs"
          [ "queue", Asc; "available_at", Asc; "leased_until", Asc ];
        raw_sql
          ~postgres:
            "CREATE INDEX jobs_claim_ready_idx\n  ON jobs (queue, available_at, id)\n  WHERE leased_until IS NULL;"
          ~sqlite:"";
        create_table "failed_jobs"
          [
            col "id" Bigserial ~constraints:[ Primary_key ];
            col "original_job_id" Bigint ~constraints:[ Not_null; Unique ];
            col "queue" Text ~constraints:[ Not_null ];
            col "job_name" Text ~constraints:[ Not_null ];
            col "payload_version" Int32
              ~constraints:
                [
                  Not_null;
                  Check
                    {
                      name = "";
                      postgres_expr = "payload_version >= 1";
                      sqlite_expr = "payload_version >= 1";
                    };
                ];
            col "payload" Jsonb ~constraints:[ Not_null ];
            col "last_error" Text ~constraints:[ Not_null ];
            col "failed_at" Timestamptz ~constraints:[ Not_null; Default_now ];
          ];
        create_index ~name:"failed_jobs_failed_at_idx" ~table:"failed_jobs"
          [ "failed_at", Desc ];
      ];
  }

let m0004_add_post_subtitle_and_attachment_ref : migration =
  {
    version = "0004";
    name = "add_post_subtitle_and_attachment_ref";
    tx_mode = Migrations.Transactional;
    ops =
      [
        add_column ~table:"posts"
          (col "subtitle" Text
             ~constraints:
               [
                 Check
                   {
                     name = "posts_subtitle_len_chk";
                     postgres_expr =
                       "subtitle IS NULL OR length(btrim(subtitle)) BETWEEN 1 AND 200";
                     sqlite_expr =
                       "subtitle IS NULL OR (length(trim(subtitle)) >= 1 AND length(trim(subtitle)) <= 200)";
                   };
               ]);
        create_table "post_attachments"
          [
            col "id" Uuid ~constraints:[ Primary_key ];
            col "post_id" Uuid
              ~constraints:
                [
                  Not_null;
                  References
                    { table = "posts"; column = "id"; on_delete = Cascade };
                ];
            col "storage_key" Text ~constraints:[ Not_null; Unique ];
            col "original_filename" Text ~constraints:[ Not_null ];
            col "mime_type" Text ~constraints:[ Not_null ];
            col "byte_size" Bigint
              ~constraints:
                [
                  Not_null;
                  Check
                    {
                      name = "post_attachments_byte_size_chk";
                      postgres_expr = "byte_size > 0";
                      sqlite_expr = "byte_size > 0";
                    };
                ];
            col "created_at" Timestamptz ~constraints:[ Not_null; Default_now ];
          ];
        create_index ~name:"idx_post_attachments_post_id"
          ~table:"post_attachments"
          [ "post_id", Asc ];
      ];
  }

let starter_migrations =
  [
    m0001_create_accounts_and_sessions;
    m0002_create_posts;
    m0003_create_jobs;
    m0004_add_post_subtitle_and_attachment_ref;
  ]
