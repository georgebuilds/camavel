(* MIT License. Dual-dialect SQLite 3 and PostgreSQL 16 Helpdesk model. *)

open Helpdesk_shared
module Patch_sql = Camavel_db.Patch_sql
module Ids = Camavel_shared.Ids

type team = {
  id : Tickets_contract.Support_team_id.t;
  slug : string;
  name : string;
}

type team_membership = {
  team : team;
  user_id : Ids.User_id.t;
  role : Tickets_contract.team_role;
}

type ticket_row = {
  id : Tickets_contract.Ticket_id.t;
  team_id : Tickets_contract.Support_team_id.t;
  team_slug : string;
  reporter_id : Ids.User_id.t;
  assignee_id : Ids.User_id.t option;
  subject : string;
  description : string;
  priority : Tickets_contract.priority;
  status : Tickets_contract.status;
  resolution_summary : string option;
  escalation_seq : int64;
  version : Ids.Int32_count.t;
  sla_due_at : string;
}

type attachment_record = {
  id : Tickets_contract.Ticket_attachment_id.t;
  ticket_id : Tickets_contract.Ticket_id.t;
  uploaded_by : Ids.User_id.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  storage_key : Camavel.Storage.Key.t;
  sha256_hex : string;
}

type version_conflict = {
  expected_version : Ids.Int32_count.t;
  actual_version : Ids.Int32_count.t;
  latest : ticket_row;
}

type triage_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

let must_ok label = function
  | Ok v -> v
  | Error msg -> failwith ("Helpdesk_app.Models.Helpdesk." ^ label ^ ": " ^ msg)

let new_team_id ~clock () =
  must_ok "new_team_id"
    (Tickets_contract.Support_team_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let new_ticket_id ~clock () =
  must_ok "new_ticket_id"
    (Tickets_contract.Ticket_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let new_attachment_id ~clock () =
  must_ok "new_attachment_id"
    (Tickets_contract.Ticket_attachment_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let ticket_row_type =
  let open Caqti_type in
  t2
    (t6 string string string string (option string) string)
    (t2 (t4 string string string (option string)) (t3 int64 int32 string))

let pg_ticket_cols =
  "t.id::text, t.team_id::text, st.slug, t.reporter_id::text, \
   t.assignee_id::text, t.subject, t.description, t.priority, t.status, \
   t.resolution_summary, t.escalation_seq, t.version, to_char(t.sla_due_at AT \
   TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"

let sqlite_ticket_cols =
  "t.id, t.team_id, st.slug, t.reporter_id, t.assignee_id, t.subject, \
   t.description, t.priority, t.status, t.resolution_summary, \
   t.escalation_seq, t.version, t.sla_due_at"

let decode_ticket
    ( (id_s, team_id_s, team_slug, reporter_id_s, assignee_id_opt, subject),
      ( (description, priority_s, status_s, resolution_summary),
        (escalation_seq, version_i32, sla_due_at) ) ) =
  let ( let* ) = Result.bind in
  let res =
    let* id = Tickets_contract.Ticket_id.of_string id_s in
    let* team_id = Tickets_contract.Support_team_id.of_string team_id_s in
    let* reporter_id = Ids.User_id.of_string reporter_id_s in
    let* assignee_id =
      match assignee_id_opt with
      | None -> Ok None
      | Some s -> Result.map Option.some (Ids.User_id.of_string s)
    in
    let* priority = Tickets_contract.priority_of_string priority_s in
    let* status = Tickets_contract.status_of_string status_s in
    let* version = Ids.Int32_count.of_int32 version_i32 in
    Ok
      {
        id;
        team_id;
        team_slug;
        reporter_id;
        assignee_id;
        subject;
        description;
        priority;
        status;
        resolution_summary;
        escalation_seq;
        version;
        sla_due_at;
      }
  in
  match res with Ok row -> Some row | Error _ -> None

let create_team_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.create_team_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO support_teams (id, slug, name) VALUES (?::uuid, ?, ?) ON \
          CONFLICT (slug) DO NOTHING")

let create_team_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.create_team_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT OR IGNORE INTO support_teams (id, slug, name) VALUES (?, ?, ?)")

let find_team_by_slug_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_team_by_slug_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t3 string string string))
      @@ "SELECT id::text, slug, name FROM support_teams WHERE slug = ?")

let find_team_by_slug_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_team_by_slug_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t3 string string string))
      @@ "SELECT id, slug, name FROM support_teams WHERE slug = ?")

let add_membership_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.add_membership_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO support_memberships (team_id, user_id, role) VALUES \
          (?::uuid, ?::uuid, ?) ON CONFLICT (team_id, user_id) DO UPDATE SET \
          role = EXCLUDED.role")

let add_membership_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.add_membership_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO support_memberships (team_id, user_id, role) VALUES (?, \
          ?, ?) ON CONFLICT (team_id, user_id) DO UPDATE SET role = \
          excluded.role")

let membership_row_type = Caqti_type.(t5 string string string string string)

let find_primary_membership_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_primary_membership_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? membership_row_type)
      @@ "SELECT st.id::text, st.slug, st.name, sm.user_id::text, sm.role FROM \
          support_memberships sm JOIN support_teams st ON st.id = sm.team_id \
          WHERE sm.user_id = ?::uuid ORDER BY sm.created_at ASC LIMIT 1")

let find_primary_membership_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_primary_membership_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? membership_row_type)
      @@ "SELECT st.id, st.slug, st.name, sm.user_id, sm.role FROM \
          support_memberships sm JOIN support_teams st ON st.id = sm.team_id \
          WHERE sm.user_id = ? ORDER BY sm.created_at ASC LIMIT 1")

let find_membership_for_team_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_membership_for_team_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? membership_row_type)
      @@ "SELECT st.id::text, st.slug, st.name, sm.user_id::text, sm.role FROM \
          support_memberships sm JOIN support_teams st ON st.id = sm.team_id \
          WHERE sm.team_id = ?::uuid AND sm.user_id = ?::uuid")

let find_membership_for_team_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_membership_for_team_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? membership_row_type)
      @@ "SELECT st.id, st.slug, st.name, sm.user_id, sm.role FROM \
          support_memberships sm JOIN support_teams st ON st.id = sm.team_id \
          WHERE sm.team_id = ? AND sm.user_id = ?")

let list_team_agents_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_team_agents_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.(t3 string string string))
      @@ "SELECT u.id::text, u.email, sm.role FROM support_memberships sm JOIN \
          users u ON u.id = sm.user_id WHERE sm.team_id = ?::uuid ORDER BY \
          u.email ASC")

let list_team_agents_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_team_agents_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.(t3 string string string))
      @@ "SELECT u.id, u.email, sm.role FROM support_memberships sm JOIN users \
          u ON u.id = sm.user_id WHERE sm.team_id = ? ORDER BY u.email ASC")

let list_tickets_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_tickets_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* ticket_row_type)
      @@ "SELECT " ^ pg_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE \
         t.team_id = ?::uuid ORDER BY t.sla_due_at ASC, t.id ASC")

let list_tickets_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_tickets_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* ticket_row_type)
      @@ "SELECT " ^ sqlite_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE \
         t.team_id = ? ORDER BY t.sla_due_at ASC, t.id ASC")

let list_tickets_status_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_tickets_status_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* ticket_row_type)
      @@ "SELECT " ^ pg_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE \
         t.team_id = ?::uuid AND t.status = ? ORDER BY t.sla_due_at ASC, t.id \
         ASC")

let list_tickets_status_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_tickets_status_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* ticket_row_type)
      @@ "SELECT " ^ sqlite_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE \
         t.team_id = ? AND t.status = ? ORDER BY t.sla_due_at ASC, t.id ASC")

let find_ticket_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_ticket_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? ticket_row_type)
      @@ "SELECT " ^ pg_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE t.id \
         = ?::uuid")

let find_ticket_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_ticket_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? ticket_row_type)
      @@ "SELECT " ^ sqlite_ticket_cols
      ^ " FROM tickets t JOIN support_teams st ON st.id = t.team_id WHERE t.id \
         = ?")

let create_ticket_param_type =
  let open Caqti_type in
  t2
    (t5 string string string (option string) string)
    (t4 string string int64 string)

let create_ticket_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.create_ticket_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (create_ticket_param_type ->. Caqti_type.unit)
      @@ "INSERT INTO tickets (id, team_id, reporter_id, assignee_id, subject, \
          description, priority, escalation_seq, sla_due_at) VALUES (?::uuid, \
          ?::uuid, ?::uuid, ?::uuid, ?, ?, ?, ?, ?::text::timestamptz)")

let create_ticket_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.create_ticket_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (create_ticket_param_type ->. Caqti_type.unit)
      @@ "INSERT INTO tickets (id, team_id, reporter_id, assignee_id, subject, \
          description, priority, escalation_seq, sla_due_at) VALUES (?, ?, ?, \
          ?, ?, ?, ?, ?, ?)")

let triage_pg_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.required_pg_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.nullable_caqti_type string))
    (t3 string string int32)

let triage_sqlite_param_type =
  let open Caqti_type in
  t2
    (t4
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.required_sqlite_caqti_type string)
       (Patch_sql.nullable_caqti_type string)
       (Patch_sql.nullable_caqti_type string))
    (t3 string string int32)

let triage_ticket_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.triage_ticket_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (triage_pg_param_type ->? Caqti_type.string)
      @@ "UPDATE tickets SET priority = CASE WHEN ?::bool THEN ? ELSE priority \
          END, status = CASE WHEN ?::bool THEN ? ELSE status END, assignee_id \
          = CASE ?::int4 WHEN 0 THEN assignee_id WHEN 1 THEN NULL ELSE ?::uuid \
          END, resolution_summary = CASE ?::int4 WHEN 0 THEN \
          resolution_summary WHEN 1 THEN NULL ELSE ? END, version = version + \
          1, updated_at = ?::text::timestamptz WHERE id = ?::uuid AND version \
          = ? RETURNING id::text")

let triage_ticket_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.triage_ticket_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (triage_sqlite_param_type ->? Caqti_type.string)
      @@ "UPDATE tickets SET priority = CASE WHEN ? = 1 THEN ? ELSE priority \
          END, status = CASE WHEN ? = 1 THEN ? ELSE status END, assignee_id = \
          CASE ? WHEN 0 THEN assignee_id WHEN 1 THEN NULL ELSE ? END, \
          resolution_summary = CASE ? WHEN 0 THEN resolution_summary WHEN 1 \
          THEN NULL ELSE ? END, version = version + 1, updated_at = ? WHERE id \
          = ? AND version = ? RETURNING id")

let attachment_row_type =
  let open Caqti_type in
  t2 (t4 string string string string) (t4 string int64 string string)

let insert_attachment_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.insert_attachment_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (attachment_row_type ->. Caqti_type.unit)
      @@ "INSERT INTO ticket_attachments (id, ticket_id, uploaded_by, \
          original_filename, mime_type, byte_size, storage_key, sha256_hex) \
          VALUES (?::uuid, ?::uuid, ?::uuid, ?, ?, ?, ?, ?)")

let insert_attachment_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.insert_attachment_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (attachment_row_type ->. Caqti_type.unit)
      @@ "INSERT INTO ticket_attachments (id, ticket_id, uploaded_by, \
          original_filename, mime_type, byte_size, storage_key, sha256_hex) \
          VALUES (?, ?, ?, ?, ?, ?, ?, ?)")

let list_attachments_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_attachments_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT id::text, ticket_id::text, uploaded_by::text, \
          original_filename, mime_type, byte_size, storage_key, sha256_hex \
          FROM ticket_attachments WHERE ticket_id = ?::uuid ORDER BY \
          created_at ASC, id ASC")

let list_attachments_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.list_attachments_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* attachment_row_type)
      @@ "SELECT id, ticket_id, uploaded_by, original_filename, mime_type, \
          byte_size, storage_key, sha256_hex FROM ticket_attachments WHERE \
          ticket_id = ? ORDER BY created_at ASC, id ASC")

let find_attachment_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_attachment_pg"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? attachment_row_type)
      @@ "SELECT id::text, ticket_id::text, uploaded_by::text, \
          original_filename, mime_type, byte_size, storage_key, sha256_hex \
          FROM ticket_attachments WHERE ticket_id = ?::uuid AND id = ?::uuid")

let find_attachment_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Helpdesk_app.Models.Helpdesk.find_attachment_sqlite"
    ~module_path:"app/models/helpdesk.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->? attachment_row_type)
      @@ "SELECT id, ticket_id, uploaded_by, original_filename, mime_type, \
          byte_size, storage_key, sha256_hex FROM ticket_attachments WHERE \
          ticket_id = ? AND id = ?")

let decode_membership (team_id_s, slug, name, user_id_s, role_s) =
  let ( let* ) = Result.bind in
  match
    let* team_id = Tickets_contract.Support_team_id.of_string team_id_s in
    let* user_id = Ids.User_id.of_string user_id_s in
    let* role = Tickets_contract.team_role_of_string role_s in
    Ok { team = { id = team_id; slug; name }; user_id; role }
  with
  | Ok m -> Some m
  | Error _ -> None

let decode_agent (user_id_s, email, role_s) =
  let ( let* ) = Result.bind in
  match
    let* id = Ids.User_id.of_string user_id_s in
    let* role = Tickets_contract.team_role_of_string role_s in
    Ok { Tickets_contract.id; email; role }
  with
  | Ok a -> Some a
  | Error _ -> None

let decode_attachment
    ( (id_s, ticket_id_s, uploaded_by_s, original_filename),
      (mime_type, byte_size, storage_key_s, sha256_hex) ) =
  let ( let* ) = Result.bind in
  match
    let* id = Tickets_contract.Ticket_attachment_id.of_string id_s in
    let* ticket_id = Tickets_contract.Ticket_id.of_string ticket_id_s in
    let* uploaded_by = Ids.User_id.of_string uploaded_by_s in
    let* storage_key =
      match Camavel.Storage.Key.of_string storage_key_s with
      | Ok k -> Ok k
      | Error _ -> Error "invalid storage key"
    in
    Ok
      {
        id;
        ticket_id;
        uploaded_by;
        original_filename;
        mime_type;
        byte_size;
        storage_key;
        sha256_hex;
      }
  with
  | Ok a -> Some a
  | Error _ -> None

let create_team_tx tx ~id ~slug ~name =
  let ins_req, find_req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        (create_team_pg_req, find_team_by_slug_pg_req)
    | Camavel_db.Dialect.Sqlite ->
        (create_team_sqlite_req, find_team_by_slug_sqlite_req)
  in
  Camavel_db.Query.exec ~name:"helpdesk.create_team" tx ins_req
    (Tickets_contract.Support_team_id.to_string id, slug, name);
  match
    Camavel_db.Query.find_opt ~name:"helpdesk.find_team_by_slug" tx find_req
      slug
  with
  | Some (tid, s, n) ->
      {
        id = must_ok "team_id" (Tickets_contract.Support_team_id.of_string tid);
        slug = s;
        name = n;
      }
  | None -> failwith "Helpdesk.create_team_tx: failed to reload team"

let add_membership_tx tx ~team_id ~user_id ~role =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> add_membership_pg_req
    | Camavel_db.Dialect.Sqlite -> add_membership_sqlite_req
  in
  Camavel_db.Query.exec ~name:"helpdesk.add_membership" tx req
    ( Tickets_contract.Support_team_id.to_string team_id,
      Ids.User_id.to_string user_id,
      Tickets_contract.team_role_to_string role )

let find_primary_membership pool user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_primary_membership_pg_req
    | Camavel_db.Dialect.Sqlite -> find_primary_membership_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"helpdesk.find_primary_membership"
       pool req
       (Ids.User_id.to_string user_id))
    decode_membership

let find_membership_for_team pool ~team_id ~user_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_membership_for_team_pg_req
    | Camavel_db.Dialect.Sqlite -> find_membership_for_team_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"helpdesk.find_membership_for_team"
       pool req
       ( Tickets_contract.Support_team_id.to_string team_id,
         Ids.User_id.to_string user_id ))
    decode_membership

let list_team_agents pool team_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_team_agents_pg_req
    | Camavel_db.Dialect.Sqlite -> list_team_agents_sqlite_req
  in
  Camavel_db.Query.On_pool.collect_list ~name:"helpdesk.list_team_agents" pool
    req
    (Tickets_contract.Support_team_id.to_string team_id)
  |> List.filter_map decode_agent

let list_team_agents_tx tx team_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> list_team_agents_pg_req
    | Camavel_db.Dialect.Sqlite -> list_team_agents_sqlite_req
  in
  Camavel_db.Query.collect_list ~name:"helpdesk.list_team_agents_tx" tx req
    (Tickets_contract.Support_team_id.to_string team_id)
  |> List.filter_map decode_agent

let list_tickets_for_team ?status pool team_id =
  let tid = Tickets_contract.Support_team_id.to_string team_id in
  let rows =
    match status with
    | None ->
        let req =
          match Camavel_db.Pool.dialect pool with
          | Camavel_db.Dialect.Postgres -> list_tickets_pg_req
          | Camavel_db.Dialect.Sqlite -> list_tickets_sqlite_req
        in
        Camavel_db.Query.On_pool.collect_list ~name:"helpdesk.list_tickets" pool
          req tid
    | Some st ->
        let req =
          match Camavel_db.Pool.dialect pool with
          | Camavel_db.Dialect.Postgres -> list_tickets_status_pg_req
          | Camavel_db.Dialect.Sqlite -> list_tickets_status_sqlite_req
        in
        Camavel_db.Query.On_pool.collect_list
          ~name:"helpdesk.list_tickets_by_status" pool req
          (tid, Tickets_contract.status_to_string st)
  in
  List.filter_map decode_ticket rows

let find_ticket pool ticket_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> find_ticket_pg_req
    | Camavel_db.Dialect.Sqlite -> find_ticket_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.On_pool.find_opt ~name:"helpdesk.find_ticket" pool req
       (Tickets_contract.Ticket_id.to_string ticket_id))
    decode_ticket

let find_ticket_tx tx ticket_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_ticket_pg_req
    | Camavel_db.Dialect.Sqlite -> find_ticket_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"helpdesk.find_ticket_tx" tx req
       (Tickets_contract.Ticket_id.to_string ticket_id))
    decode_ticket

let create_ticket_tx tx ~id ~team_id ~reporter_id ?assignee_id
    ?(escalation_seq = 9007199254740993L)
    (input : Tickets_contract.create_ticket_input) =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> create_ticket_pg_req
    | Camavel_db.Dialect.Sqlite -> create_ticket_sqlite_req
  in
  Camavel_db.Query.exec ~name:"helpdesk.create_ticket" tx req
    ( ( Tickets_contract.Ticket_id.to_string id,
        Tickets_contract.Support_team_id.to_string team_id,
        Ids.User_id.to_string reporter_id,
        Option.map Ids.User_id.to_string assignee_id,
        input.subject ),
      ( input.description,
        Tickets_contract.priority_to_string input.priority,
        escalation_seq,
        input.sla_due_at ) );
  match find_ticket_tx tx id with
  | Some row -> row
  | None -> failwith "Helpdesk.create_ticket_tx: inserted ticket not found"

let triage_ticket_tx tx ~now_iso ~ticket_id
    (input : Tickets_contract.triage_ticket_input) =
  let raw_id = Tickets_contract.Ticket_id.to_string ticket_id in
  let expected_i32 = Ids.Int32_count.to_int32 input.version in
  let assignee_p =
    Patch_sql.encode_nullable Ids.User_id.to_string input.assignee_id
  in
  let resolution_p =
    Patch_sql.encode_nullable (fun s -> s) input.resolution_summary
  in
  let ( let* ) = Result.bind in
  let updated_opt_res =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> (
        let encoded =
          let* priority_p =
            Patch_sql.encode_required ~fallback:"normal"
              Tickets_contract.priority_to_string input.priority
          in
          let* status_p =
            Patch_sql.encode_required ~fallback:"open"
              Tickets_contract.status_to_string input.status
          in
          Ok
            ( (priority_p, status_p, assignee_p, resolution_p),
              (now_iso, raw_id, expected_i32) )
        in
        match encoded with
        | Error `Cannot_clear_required -> Error `Cannot_clear_required
        | Ok params ->
            Ok
              (Camavel_db.Query.find_opt ~name:"helpdesk.triage_ticket" tx
                 triage_ticket_pg_req params))
    | Camavel_db.Dialect.Sqlite -> (
        let encoded =
          let* priority_p =
            Patch_sql.encode_required_sqlite ~fallback:"normal"
              Tickets_contract.priority_to_string input.priority
          in
          let* status_p =
            Patch_sql.encode_required_sqlite ~fallback:"open"
              Tickets_contract.status_to_string input.status
          in
          Ok
            ( (priority_p, status_p, assignee_p, resolution_p),
              (now_iso, raw_id, expected_i32) )
        in
        match encoded with
        | Error `Cannot_clear_required -> Error `Cannot_clear_required
        | Ok params ->
            Ok
              (Camavel_db.Query.find_opt ~name:"helpdesk.triage_ticket" tx
                 triage_ticket_sqlite_req params))
  in
  match updated_opt_res with
  | Error _ as err -> err
  | Ok (Some _) -> (
      match find_ticket_tx tx ticket_id with
      | Some row -> Ok row
      | None ->
          Error
            (`Not_found { Camavel_db.Error.resource = "ticket"; id = raw_id }))
  | Ok None -> (
      match find_ticket_tx tx ticket_id with
      | None ->
          Error
            (`Not_found { Camavel_db.Error.resource = "ticket"; id = raw_id })
      | Some latest ->
          Error
            (`Version_conflict
               {
                 expected_version = input.version;
                 actual_version = latest.version;
                 latest;
               }))

let insert_attachment_tx tx (att : attachment_record) =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> insert_attachment_pg_req
    | Camavel_db.Dialect.Sqlite -> insert_attachment_sqlite_req
  in
  Camavel_db.Query.exec ~name:"helpdesk.insert_attachment" tx req
    ( ( Tickets_contract.Ticket_attachment_id.to_string att.id,
        Tickets_contract.Ticket_id.to_string att.ticket_id,
        Ids.User_id.to_string att.uploaded_by,
        att.original_filename ),
      ( att.mime_type,
        att.byte_size,
        Camavel.Storage.Key.to_string att.storage_key,
        att.sha256_hex ) );
  att

let list_attachments_for_ticket pool ticket_id =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> list_attachments_pg_req
    | Camavel_db.Dialect.Sqlite -> list_attachments_sqlite_req
  in
  Camavel_db.Query.On_pool.collect_list ~name:"helpdesk.list_attachments" pool
    req
    (Tickets_contract.Ticket_id.to_string ticket_id)
  |> List.filter_map decode_attachment

let find_attachment_for_ticket_tx tx ~ticket_id ~attachment_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> find_attachment_pg_req
    | Camavel_db.Dialect.Sqlite -> find_attachment_sqlite_req
  in
  Option.bind
    (Camavel_db.Query.find_opt ~name:"helpdesk.find_attachment" tx req
       ( Tickets_contract.Ticket_id.to_string ticket_id,
         Tickets_contract.Ticket_attachment_id.to_string attachment_id ))
    decode_attachment

let ticket_to_dto ~(agents : Tickets_contract.agent_summary list)
    (row : ticket_row) : Tickets_contract.ticket_dto =
  let assignee =
    Option.bind row.assignee_id (fun aid ->
        List.find_opt
          (fun (a : Tickets_contract.agent_summary) ->
            Ids.User_id.equal a.id aid)
          agents)
  in
  {
    id = row.id;
    team_id = row.team_id;
    team_slug = row.team_slug;
    subject = row.subject;
    description = row.description;
    priority = row.priority;
    status = row.status;
    assignee;
    resolution_summary = row.resolution_summary;
    escalation_seq = row.escalation_seq;
    version = row.version;
    sla_due_at = row.sla_due_at;
  }

let attachment_to_dto (att : attachment_record) :
    Tickets_contract.attachment_dto =
  {
    id = att.id;
    original_filename = att.original_filename;
    mime_type = att.mime_type;
    byte_size = att.byte_size;
    sha256_hex = att.sha256_hex;
    download_url =
      Camavel_shared.Route.url
        Helpdesk_shared.Web_paths.ticket_attachments_download
        (att.ticket_id, att.id);
  }

let ensure_registered () =
  ignore create_team_pg_req;
  ignore create_team_sqlite_req;
  ignore find_team_by_slug_pg_req;
  ignore find_team_by_slug_sqlite_req;
  ignore add_membership_pg_req;
  ignore add_membership_sqlite_req;
  ignore find_primary_membership_pg_req;
  ignore find_primary_membership_sqlite_req;
  ignore find_membership_for_team_pg_req;
  ignore find_membership_for_team_sqlite_req;
  ignore list_team_agents_pg_req;
  ignore list_team_agents_sqlite_req;
  ignore list_tickets_pg_req;
  ignore list_tickets_sqlite_req;
  ignore list_tickets_status_pg_req;
  ignore list_tickets_status_sqlite_req;
  ignore find_ticket_pg_req;
  ignore find_ticket_sqlite_req;
  ignore create_ticket_pg_req;
  ignore create_ticket_sqlite_req;
  ignore triage_ticket_pg_req;
  ignore triage_ticket_sqlite_req;
  ignore insert_attachment_pg_req;
  ignore insert_attachment_sqlite_req;
  ignore list_attachments_pg_req;
  ignore list_attachments_sqlite_req;
  ignore find_attachment_pg_req;
  ignore find_attachment_sqlite_req
