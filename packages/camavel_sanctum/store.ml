(* MIT License. Dual-dialect storage for personal access tokens and events. *)

type origin = Settings | Cli | Password | Device

let origin_to_string = function
  | Settings -> "settings"
  | Cli -> "cli"
  | Password -> "password"
  | Device -> "device"

let origin_of_string = function
  | "settings" -> Some Settings
  | "cli" -> Some Cli
  | "password" -> Some Password
  | "device" -> Some Device
  | _ -> None

type revocation_reason =
  | Owner
  | Operator
  | Password_reset
  | Origin_revoked
  | Rotated
  | Signed_out_everywhere

let revocation_reason_to_string = function
  | Owner -> "owner"
  | Operator -> "operator"
  | Password_reset -> "password_reset"
  | Origin_revoked -> "origin_revoked"
  | Rotated -> "rotated"
  | Signed_out_everywhere -> "signed_out_everywhere"

let revocation_reason_of_string = function
  | "owner" -> Some Owner
  | "operator" -> Some Operator
  | "password_reset" -> Some Password_reset
  | "origin_revoked" -> Some Origin_revoked
  | "rotated" -> Some Rotated
  | "signed_out_everywhere" -> Some Signed_out_everywhere
  | _ -> None

type event_kind =
  | Created
  | First_used
  | Revoked
  | Rotated
  | Refused_ability
  | Refused_revoked
  | Refused_expired
  | Refused_wrong_secret

let event_kind_to_string = function
  | Created -> "created"
  | First_used -> "first_used"
  | Revoked -> "revoked"
  | Rotated -> "rotated"
  | Refused_ability -> "refused_ability"
  | Refused_revoked -> "refused_revoked"
  | Refused_expired -> "refused_expired"
  | Refused_wrong_secret -> "refused_wrong_secret"

let event_kind_of_string = function
  | "created" -> Some Created
  | "first_used" -> Some First_used
  | "revoked" -> Some Revoked
  | "rotated" -> Some Rotated
  | "refused_ability" -> Some Refused_ability
  | "refused_revoked" -> Some Refused_revoked
  | "refused_expired" -> Some Refused_expired
  | "refused_wrong_secret" -> Some Refused_wrong_secret
  | _ -> None

type token = {
  id : string;
  user_id : Camavel_shared.Ids.User_id.t;
  name : string;
  lookup_id : string;
  token_hash : string;
  abilities : string list;
  origin : origin;
  origin_ref : string option;
  created_at : Ptime.t;
  expires_at : Ptime.t;
  last_used_at : Ptime.t option;
  revoked_at : Ptime.t option;
  revoked_reason : revocation_reason option;
  last_used_ip : string option;
  last_used_user_agent : string option;
}

type event = {
  id : int64;
  token_id : string option;
  user_id : Camavel_shared.Ids.User_id.t option;
  lookup_id : string option;
  event : event_kind;
  actor : string;
  detail : Yojson.Safe.t;
  ip : string option;
  occurred_at : Ptime.t;
}

let rfc3339 t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 t

let ptime_of_string raw =
  match Ptime.of_rfc3339 raw with
  | Ok (t, _, _) -> Some t
  | Error _ -> (
      match Ptime.of_rfc3339 (raw ^ "Z") with
      | Ok (t, _, _) -> Some t
      | Error _ -> None)

let sub_seconds t seconds =
  match Ptime.sub_span t (Ptime.Span.of_int_s seconds) with
  | Some t -> t
  | None -> Ptime.epoch

let abilities_to_json abilities =
  `List (List.map (fun a -> `String a) abilities)

let abilities_of_string raw =
  match Yojson.Safe.from_string raw with
  | `List items ->
      Some (List.filter_map (function `String s -> Some s | _ -> None) items)
  | _ | (exception Yojson.Json_error _) -> None

module Migration = struct
  let postgres_sql =
    {|CREATE TABLE personal_access_tokens (
  id                    UUID PRIMARY KEY,
  user_id               UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  name                  TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_name_len_chk
                          CHECK (length(name) BETWEEN 1 AND 80),
  lookup_id             TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_lookup_id_key UNIQUE
                          CONSTRAINT personal_access_tokens_lookup_id_chk
                          CHECK (lookup_id ~ '^[0-9A-Za-z]{12}$'),
  token_hash            TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_token_hash_key UNIQUE
                          CONSTRAINT personal_access_tokens_token_hash_chk
                          CHECK (token_hash ~ '^[0-9a-f]{64}$'),
  abilities             JSONB NOT NULL
                          CONSTRAINT personal_access_tokens_abilities_chk
                          CHECK (jsonb_typeof(abilities) = 'array'
                                 AND jsonb_array_length(abilities) > 0),
  origin                TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_origin_chk
                          CHECK (origin IN ('settings', 'cli', 'password', 'device')),
  origin_ref            TEXT,
  created_at            TIMESTAMPTZ NOT NULL,
  expires_at            TIMESTAMPTZ NOT NULL
                          CONSTRAINT personal_access_tokens_expiry_chk
                          CHECK (expires_at > created_at),
  last_used_at          TIMESTAMPTZ,
  revoked_at            TIMESTAMPTZ,
  revoked_reason        TEXT
                          CONSTRAINT personal_access_tokens_revoked_reason_chk
                          CHECK (revoked_reason IS NULL
                                 OR revoked_reason IN ('owner', 'operator',
                                    'password_reset', 'origin_revoked', 'rotated',
                                    'signed_out_everywhere')),
  last_used_ip          TEXT,
  last_used_user_agent  TEXT,
  CONSTRAINT personal_access_tokens_revocation_pair_chk
    CHECK ((revoked_at IS NULL) = (revoked_reason IS NULL))
);

CREATE INDEX idx_personal_access_tokens_user_created
  ON personal_access_tokens (user_id, created_at DESC);

CREATE INDEX idx_personal_access_tokens_user_active_expiry
  ON personal_access_tokens (user_id, expires_at)
  WHERE revoked_at IS NULL;

CREATE INDEX idx_personal_access_tokens_user_origin_ref
  ON personal_access_tokens (user_id, origin_ref)
  WHERE origin_ref IS NOT NULL;

CREATE INDEX idx_personal_access_tokens_expires_at
  ON personal_access_tokens (expires_at);

CREATE INDEX idx_personal_access_tokens_revoked_at
  ON personal_access_tokens (revoked_at)
  WHERE revoked_at IS NOT NULL;

CREATE TABLE personal_access_token_events (
  id           BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  token_id     UUID,
  user_id      UUID REFERENCES users(id) ON DELETE SET NULL,
  lookup_id    TEXT,
  event        TEXT NOT NULL
                 CONSTRAINT personal_access_token_events_event_chk
                 CHECK (event IN ('created', 'first_used', 'revoked', 'rotated',
                    'refused_ability', 'refused_revoked', 'refused_expired',
                    'refused_wrong_secret')),
  actor        TEXT NOT NULL,
  detail       JSONB NOT NULL DEFAULT '{}'::jsonb
                 CONSTRAINT personal_access_token_events_detail_chk
                 CHECK (jsonb_typeof(detail) = 'object'),
  ip           TEXT,
  occurred_at  TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_personal_access_token_events_token_time
  ON personal_access_token_events (token_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_user_time
  ON personal_access_token_events (user_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_time
  ON personal_access_token_events (occurred_at);
|}

  let sqlite_sql =
    {|CREATE TABLE personal_access_tokens (
  id                    TEXT PRIMARY KEY,
  user_id               TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  name                  TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_name_len_chk
                          CHECK (length(name) BETWEEN 1 AND 80),
  lookup_id             TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_lookup_id_key UNIQUE
                          CONSTRAINT personal_access_tokens_lookup_id_chk
                          CHECK (length(lookup_id) = 12
                                 AND lookup_id NOT GLOB '*[^0-9A-Za-z]*'),
  token_hash            TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_token_hash_key UNIQUE
                          CONSTRAINT personal_access_tokens_token_hash_chk
                          CHECK (length(token_hash) = 64
                                 AND token_hash NOT GLOB '*[^0-9a-f]*'),
  abilities             TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_abilities_chk
                          CHECK (json_valid(abilities)
                                 AND json_array_length(abilities) > 0),
  origin                TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_origin_chk
                          CHECK (origin IN ('settings', 'cli', 'password', 'device')),
  origin_ref            TEXT,
  created_at            TEXT NOT NULL,
  expires_at            TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_expiry_chk
                          CHECK (expires_at > created_at),
  last_used_at          TEXT,
  revoked_at            TEXT,
  revoked_reason        TEXT
                          CONSTRAINT personal_access_tokens_revoked_reason_chk
                          CHECK (revoked_reason IS NULL
                                 OR revoked_reason IN ('owner', 'operator',
                                    'password_reset', 'origin_revoked', 'rotated',
                                    'signed_out_everywhere')),
  last_used_ip          TEXT,
  last_used_user_agent  TEXT,
  CONSTRAINT personal_access_tokens_revocation_pair_chk
    CHECK ((revoked_at IS NULL) = (revoked_reason IS NULL))
);

CREATE INDEX idx_personal_access_tokens_user_created
  ON personal_access_tokens (user_id, created_at DESC);

CREATE INDEX idx_personal_access_tokens_user_active_expiry
  ON personal_access_tokens (user_id, expires_at)
  WHERE revoked_at IS NULL;

CREATE INDEX idx_personal_access_tokens_user_origin_ref
  ON personal_access_tokens (user_id, origin_ref)
  WHERE origin_ref IS NOT NULL;

CREATE INDEX idx_personal_access_tokens_expires_at
  ON personal_access_tokens (expires_at);

CREATE INDEX idx_personal_access_tokens_revoked_at
  ON personal_access_tokens (revoked_at)
  WHERE revoked_at IS NOT NULL;

CREATE TABLE personal_access_token_events (
  id           INTEGER PRIMARY KEY AUTOINCREMENT,
  token_id     TEXT,
  user_id      TEXT REFERENCES users(id) ON DELETE SET NULL,
  lookup_id    TEXT,
  event        TEXT NOT NULL
                 CONSTRAINT personal_access_token_events_event_chk
                 CHECK (event IN ('created', 'first_used', 'revoked', 'rotated',
                    'refused_ability', 'refused_revoked', 'refused_expired',
                    'refused_wrong_secret')),
  actor        TEXT NOT NULL,
  detail       TEXT NOT NULL DEFAULT '{}'
                 CONSTRAINT personal_access_token_events_detail_chk
                 CHECK (json_valid(detail) AND json_type(detail) = 'object'),
  ip           TEXT,
  occurred_at  TEXT NOT NULL
);

CREATE INDEX idx_personal_access_token_events_token_time
  ON personal_access_token_events (token_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_user_time
  ON personal_access_token_events (user_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_time
  ON personal_access_token_events (occurred_at);
|}

  let source ~directory =
    Camavel_migrations.Migration_source.make ~namespace:"camavel_sanctum"
      ~directory ()
end

let select_columns =
  "id, user_id, name, lookup_id, token_hash, abilities, origin, origin_ref, \
   created_at, expires_at, last_used_at, revoked_at, revoked_reason, \
   last_used_ip, last_used_user_agent"

let select_columns_pg =
  "id::text, user_id::text, name, lookup_id, token_hash, abilities::text, \
   origin, origin_ref, created_at, expires_at, last_used_at, revoked_at, \
   revoked_reason, last_used_ip, last_used_user_agent"

let row_type_pg =
  Caqti_type.(
    t3
      (t6 string string string string string string)
      (t6 string (option string) ptime ptime (option ptime) (option ptime))
      (t3 (option string) (option string) (option string)))

let row_type_sqlite =
  Caqti_type.(
    t3
      (t6 string string string string string string)
      (t6 string (option string) string string (option string) (option string))
      (t3 (option string) (option string) (option string)))

let record_of_row
    ( (id, user_id, name, lookup_id, token_hash, abilities),
      (origin, origin_ref, created_at, expires_at, last_used_at, revoked_at),
      (revoked_reason, last_used_ip, last_used_user_agent) ) =
  match
    ( Camavel_shared.Ids.User_id.of_string user_id,
      origin_of_string origin,
      Option.bind revoked_reason revocation_reason_of_string,
      ptime_of_string created_at,
      ptime_of_string expires_at,
      Option.bind last_used_at ptime_of_string,
      Option.bind revoked_at ptime_of_string,
      abilities_of_string abilities )
  with
  | ( Ok user_id,
      Some origin,
      reason,
      Some created_at,
      Some expires_at,
      last_used_at,
      revoked_at,
      Some abilities ) ->
      Some
        {
          id;
          user_id;
          name;
          lookup_id;
          token_hash;
          abilities;
          origin;
          origin_ref;
          created_at;
          expires_at;
          last_used_at;
          revoked_at;
          revoked_reason = reason;
          last_used_ip;
          last_used_user_agent;
        }
  | _ -> None

let record_of_row_pg row =
  let ( (id, user_id, name, lookup_id, token_hash, abilities),
        (origin, origin_ref, created_at, expires_at, last_used_at, revoked_at),
        (revoked_reason, last_used_ip, last_used_user_agent) ) =
    row
  in
  record_of_row
    ( (id, user_id, name, lookup_id, token_hash, abilities),
      ( origin,
        origin_ref,
        rfc3339 created_at,
        rfc3339 expires_at,
        Option.map rfc3339 last_used_at,
        Option.map rfc3339 revoked_at ),
      (revoked_reason, last_used_ip, last_used_user_agent) )

let find_by_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.find_by_id_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? row_type_pg)
      @@ "SELECT " ^ select_columns_pg
      ^ " FROM personal_access_tokens WHERE id = ?::text::uuid")

let find_by_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.find_by_id_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? row_type_sqlite)
      @@ "SELECT " ^ select_columns
      ^ " FROM personal_access_tokens WHERE id = ?")

let find_by_lookup_id_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.find_by_lookup_id_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? row_type_pg)
      @@ "SELECT " ^ select_columns_pg
      ^ " FROM personal_access_tokens WHERE lookup_id = ?")

let find_by_lookup_id_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.find_by_lookup_id_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? row_type_sqlite)
      @@ "SELECT " ^ select_columns
      ^ " FROM personal_access_tokens WHERE lookup_id = ?")

let list_for_user_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.list_for_user_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* row_type_pg)
      @@ "SELECT " ^ select_columns_pg
      ^ " FROM personal_access_tokens WHERE user_id = ?::text::uuid ORDER BY \
         created_at DESC")

let list_for_user_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.list_for_user_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* row_type_sqlite)
      @@ "SELECT " ^ select_columns
      ^ " FROM personal_access_tokens WHERE user_id = ? ORDER BY created_at \
         DESC")

let insert_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.insert_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t3
          (t6 string string string string string string)
          (t4 string (option string) ptime ptime)
          (t2 (option string) (option string)))
      ->. Caqti_type.unit
      @@ "INSERT INTO personal_access_tokens (id, user_id, name, lookup_id, \
          token_hash, abilities, origin, origin_ref, created_at, expires_at, \
          last_used_ip, last_used_user_agent) VALUES (?::text::uuid, \
          ?::text::uuid, ?, ?, ?, ?::jsonb, ?, ?, ?::timestamptz, \
          ?::timestamptz, ?, ?)")

let insert_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.insert_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t3
          (t6 string string string string string string)
          (t4 string (option string) string string)
          (t2 (option string) (option string)))
      ->. Caqti_type.unit
      @@ "INSERT INTO personal_access_tokens (id, user_id, name, lookup_id, \
          token_hash, abilities, origin, origin_ref, created_at, expires_at, \
          last_used_ip, last_used_user_agent) VALUES (?, ?, ?, ?, ?, ?, ?, ?, \
          ?, ?, ?, ?)")

let revoke_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.revoke_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 ptime string string) ->* Caqti_type.string)
      @@ "UPDATE personal_access_tokens SET revoked_at = ?::timestamptz, \
          revoked_reason = ? WHERE id = ?::text::uuid AND revoked_at IS NULL \
          RETURNING id::text")

let revoke_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.revoke_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->* Caqti_type.string)
      @@ "UPDATE personal_access_tokens SET revoked_at = ?, revoked_reason = ? \
          WHERE id = ? AND revoked_at IS NULL RETURNING id")

let revoke_by_origin_ref_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.revoke_by_origin_ref_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 ptime string string string) ->* Caqti_type.string)
      @@ "UPDATE personal_access_tokens SET revoked_at = ?::timestamptz, \
          revoked_reason = ? WHERE user_id = ?::text::uuid AND origin_ref = ? \
          AND revoked_at IS NULL RETURNING id::text")

let revoke_by_origin_ref_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.revoke_by_origin_ref_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string string) ->* Caqti_type.string)
      @@ "UPDATE personal_access_tokens SET revoked_at = ?, revoked_reason = ? \
          WHERE user_id = ? AND origin_ref = ? AND revoked_at IS NULL \
          RETURNING id")

let revoke_all_for_user_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.revoke_all_for_user_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 ptime string string) ->* Caqti_type.(t2 string string))
      @@ "UPDATE personal_access_tokens SET revoked_at = ?::timestamptz, \
          revoked_reason = ? WHERE user_id = ?::text::uuid AND revoked_at IS \
          NULL RETURNING id::text, lookup_id")

let revoke_all_for_user_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.revoke_all_for_user_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->* Caqti_type.(t2 string string))
      @@ "UPDATE personal_access_tokens SET revoked_at = ?, revoked_reason = ? \
          WHERE user_id = ? AND revoked_at IS NULL RETURNING id, lookup_id")

let touch_last_used_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.touch_last_used_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 ptime (option string) (option string) string ptime)
      ->* Caqti_type.string
      @@ "UPDATE personal_access_tokens SET last_used_at = ?::timestamptz, \
          last_used_ip = COALESCE(?, last_used_ip), last_used_user_agent = \
          COALESCE(?, last_used_user_agent) WHERE id = ?::text::uuid AND \
          (last_used_at IS NULL OR last_used_at < ?::timestamptz) RETURNING \
          id::text")

let touch_last_used_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.touch_last_used_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string (option string) (option string) string string)
      ->* Caqti_type.string
      @@ "UPDATE personal_access_tokens SET last_used_at = ?, last_used_ip = \
          COALESCE(?, last_used_ip), last_used_user_agent = COALESCE(?, \
          last_used_user_agent) WHERE id = ? AND (last_used_at IS NULL OR \
          last_used_at < ?) RETURNING id")

let active_count_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.active_count_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string ptime) ->! Caqti_type.int64)
      @@ "SELECT COUNT(*) FROM personal_access_tokens WHERE user_id = \
          ?::text::uuid AND revoked_at IS NULL AND expires_at > ?::timestamptz")

let active_count_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.active_count_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->! Caqti_type.int64)
      @@ "SELECT COUNT(*) FROM personal_access_tokens WHERE user_id = ? AND \
          revoked_at IS NULL AND expires_at > ?")

let token_prune_predicate cutoff =
  " FROM personal_access_tokens WHERE expires_at < " ^ cutoff
  ^ " OR (revoked_at IS NOT NULL AND revoked_at < " ^ cutoff ^ ")"

let event_prune_predicate cutoff =
  " FROM personal_access_token_events WHERE occurred_at < " ^ cutoff

let prune_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.prune_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 ptime ptime) ->* Caqti_type.string)
      @@ "DELETE"
      ^ token_prune_predicate "?::timestamptz"
      ^ " RETURNING id::text")

let prune_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.prune_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.string)
      @@ "DELETE" ^ token_prune_predicate "?" ^ " RETURNING id")

let prune_events_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.prune_events_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.ptime ->* Caqti_type.int64)
      @@ "DELETE"
      ^ event_prune_predicate "?::timestamptz"
      ^ " RETURNING id")

let prune_events_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.prune_events_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.int64)
      @@ "DELETE" ^ event_prune_predicate "?" ^ " RETURNING id")

let insert_event_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.insert_event_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 (option string) (option string) (option string) string string)
          (t3 string (option string) ptime))
      ->! Caqti_type.int64
      @@ "INSERT INTO personal_access_token_events (token_id, user_id, \
          lookup_id, event, actor, detail, ip, occurred_at) VALUES \
          (?::text::uuid, ?::text::uuid, ?, ?, ?, ?::jsonb, ?, ?::timestamptz) \
          RETURNING id")

let insert_event_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.insert_event_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      Caqti_type.(
        t2
          (t5 (option string) (option string) (option string) string string)
          (t3 string (option string) string))
      ->! Caqti_type.int64
      @@ "INSERT INTO personal_access_token_events (token_id, user_id, \
          lookup_id, event, actor, detail, ip, occurred_at) VALUES (?, ?, ?, \
          ?, ?, ?, ?, ?) RETURNING id")

let event_row_type_pg =
  Caqti_type.(
    t2
      (t5 int64 (option string) (option string) (option string) string)
      (t4 string string (option string) ptime))

let event_row_type_sqlite =
  Caqti_type.(
    t2
      (t5 int64 (option string) (option string) (option string) string)
      (t4 string string (option string) string))

let list_events_for_token_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.list_events_for_token_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string int) ->* event_row_type_pg)
      @@ "SELECT id, token_id::text, user_id::text, lookup_id, event, actor, \
          detail::text, ip, occurred_at FROM personal_access_token_events \
          WHERE token_id = ?::text::uuid ORDER BY occurred_at DESC LIMIT ?")

let list_events_for_token_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.list_events_for_token_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string int) ->* event_row_type_sqlite)
      @@ "SELECT id, token_id, user_id, lookup_id, event, actor, detail, ip, \
          occurred_at FROM personal_access_token_events WHERE token_id = ? \
          ORDER BY occurred_at DESC LIMIT ?")

let event_of_row_pg
    ((id, token_id, user_id, lookup_id, event), (actor, detail, ip, occurred_at))
    =
  match event_kind_of_string event with
  | None -> None
  | Some event ->
      let user_id =
        Option.bind user_id (fun s ->
            match Camavel_shared.Ids.User_id.of_string s with
            | Ok id -> Some id
            | Error _ -> None)
      in
      let detail =
        match Yojson.Safe.from_string detail with
        | json -> json
        | exception Yojson.Json_error _ -> `Assoc []
      in
      Some
        {
          id;
          token_id;
          user_id;
          lookup_id;
          event;
          actor;
          detail;
          ip;
          occurred_at;
        }

let event_of_row_sqlite
    ((id, token_id, user_id, lookup_id, event), (actor, detail, ip, occurred_at))
    =
  match event_kind_of_string event with
  | None -> None
  | Some event ->
      let user_id =
        Option.bind user_id (fun s ->
            match Camavel_shared.Ids.User_id.of_string s with
            | Ok id -> Some id
            | Error _ -> None)
      in
      let detail =
        match Yojson.Safe.from_string detail with
        | json -> json
        | exception Yojson.Json_error _ -> `Assoc []
      in
      let occurred_at =
        match ptime_of_string occurred_at with
        | Some t -> t
        | None -> Ptime.epoch
      in
      Some
        {
          id;
          token_id;
          user_id;
          lookup_id;
          event;
          actor;
          detail;
          ip;
          occurred_at;
        }

let is_pg_pool pool = Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres
let is_pg_tx tx = Camavel_db.Tx.dialect tx = Camavel_db.Dialect.Postgres

let find_by_id pool id =
  if is_pg_pool pool then
    Option.bind
      (Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_by_id" pool
         find_by_id_pg_req id)
      record_of_row_pg
  else
    Option.bind
      (Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_by_id" pool
         find_by_id_sqlite_req id)
      record_of_row

let find_by_lookup_id pool lookup_id =
  if is_pg_pool pool then
    Option.bind
      (Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_by_lookup_id" pool
         find_by_lookup_id_pg_req lookup_id)
      record_of_row_pg
  else
    Option.bind
      (Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_by_lookup_id" pool
         find_by_lookup_id_sqlite_req lookup_id)
      record_of_row

let list_for_user pool user_id =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_for_user" pool
      list_for_user_pg_req uid
    |> List.filter_map record_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_for_user" pool
      list_for_user_sqlite_req uid
    |> List.filter_map record_of_row

let list_all_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.list_all_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->* row_type_pg)
      @@ "SELECT " ^ select_columns_pg
      ^ " FROM personal_access_tokens ORDER BY created_at DESC, lookup_id")

let list_all_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.list_all_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->* row_type_sqlite)
      @@ "SELECT " ^ select_columns
      ^ " FROM personal_access_tokens ORDER BY created_at DESC, lookup_id")

let list_all pool =
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_all" pool
      list_all_pg_req ()
    |> List.filter_map record_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_all" pool
      list_all_sqlite_req ()
    |> List.filter_map record_of_row

let find_user_email_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.find_user_email_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT email FROM users WHERE id = ?::text::uuid")

let find_user_email_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.find_user_email_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT email FROM users WHERE id = ?")

let find_user_email_by_id pool user_id =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_user_email" pool
      find_user_email_pg_req uid
  else
    Camavel_db.Query.On_pool.find_opt ~name:"sanctum.find_user_email" pool
      find_user_email_sqlite_req uid

let insert tx ~id ~user_id ~name ~lookup_id ~token_hash ~abilities ~origin
    ?origin_ref ~created_at ~expires_at ?last_used_ip ?last_used_user_agent () =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  let abilities_json = Yojson.Safe.to_string (abilities_to_json abilities) in
  let origin_s = origin_to_string origin in
  if is_pg_tx tx then
    Camavel_db.Query.exec ~name:"sanctum.insert" tx insert_pg_req
      ( (id, uid, name, lookup_id, token_hash, abilities_json),
        (origin_s, origin_ref, created_at, expires_at),
        (last_used_ip, last_used_user_agent) )
  else
    Camavel_db.Query.exec ~name:"sanctum.insert" tx insert_sqlite_req
      ( (id, uid, name, lookup_id, token_hash, abilities_json),
        (origin_s, origin_ref, rfc3339 created_at, rfc3339 expires_at),
        (last_used_ip, last_used_user_agent) );
  {
    id;
    user_id;
    name;
    lookup_id;
    token_hash;
    abilities;
    origin;
    origin_ref;
    created_at;
    expires_at;
    last_used_at = None;
    revoked_at = None;
    revoked_reason = None;
    last_used_ip;
    last_used_user_agent;
  }

let revoke tx ~now ~id ~reason =
  let reason = revocation_reason_to_string reason in
  let updated =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.revoke" tx revoke_pg_req
        (now, reason, id)
    else
      Camavel_db.Query.collect_list ~name:"sanctum.revoke" tx revoke_sqlite_req
        (rfc3339 now, reason, id)
  in
  updated <> []

let revoke_by_origin_ref tx ~now ~user_id ~origin_ref =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  let reason = revocation_reason_to_string Origin_revoked in
  let updated =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.revoke_by_origin_ref" tx
        revoke_by_origin_ref_pg_req
        (now, reason, uid, origin_ref)
    else
      Camavel_db.Query.collect_list ~name:"sanctum.revoke_by_origin_ref" tx
        revoke_by_origin_ref_sqlite_req
        (rfc3339 now, reason, uid, origin_ref)
  in
  List.length updated

let touch_last_used tx ~now ~window_s ~id ?ip ?user_agent () =
  let cutoff = sub_seconds now window_s in
  let updated =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.touch_last_used" tx
        touch_last_used_pg_req
        (now, ip, user_agent, id, cutoff)
    else
      Camavel_db.Query.collect_list ~name:"sanctum.touch_last_used" tx
        touch_last_used_sqlite_req
        (rfc3339 now, ip, user_agent, id, rfc3339 cutoff)
  in
  updated <> []

let active_count pool ~now user_id =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  let count =
    if is_pg_pool pool then
      Camavel_db.Query.On_pool.find ~name:"sanctum.active_count" pool
        active_count_pg_req (uid, now)
    else
      Camavel_db.Query.On_pool.find ~name:"sanctum.active_count" pool
        active_count_sqlite_req
        (uid, rfc3339 now)
  in
  Int64.to_int count

let retention_cutoff ~now ~retention_days =
  if retention_days > max_int / 86_400 || retention_days < 0 then None
  else
    let now = Ptime.truncate ~frac_s:6 now in
    Ptime.sub_span now (Ptime.Span.of_int_s (retention_days * 86_400))

let prune_cutoff now retention_days =
  match retention_cutoff ~now ~retention_days with
  | Some cutoff -> cutoff
  | None ->
      invalid_arg "Sanctum retention cutoff is outside the supported range"

let prune tx ~now ~retention_days =
  let cutoff = prune_cutoff now retention_days in
  let deleted =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.prune" tx prune_pg_req
        (cutoff, cutoff)
    else
      Camavel_db.Query.collect_list ~name:"sanctum.prune" tx prune_sqlite_req
        (rfc3339 cutoff, rfc3339 cutoff)
  in
  List.length deleted

let prune_events tx ~now ~retention_days =
  let cutoff = prune_cutoff now retention_days in
  let deleted =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.prune_events" tx
        prune_events_pg_req cutoff
    else
      Camavel_db.Query.collect_list ~name:"sanctum.prune_events" tx
        prune_events_sqlite_req (rfc3339 cutoff)
  in
  List.length deleted

let prune_counts_sql cutoff =
  "SELECT (SELECT COUNT(*)"
  ^ token_prune_predicate cutoff
  ^ "), (SELECT COUNT(*)"
  ^ event_prune_predicate cutoff
  ^ ")"

let count_prunable_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Store.count_prunable_pg"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 ptime ptime ptime) ->! Caqti_type.(t2 int64 int64))
      @@ prune_counts_sql "?::timestamptz")

let count_prunable_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Store.count_prunable_sqlite"
    ~module_path:"packages/camavel_sanctum/store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->! Caqti_type.(t2 int64 int64))
      @@ prune_counts_sql "?")

let count_prunable pool ~now ~retention_days ~event_retention_days =
  let token_cutoff = prune_cutoff now retention_days in
  let event_cutoff = prune_cutoff now event_retention_days in
  let tokens, events =
    if is_pg_pool pool then
      Camavel_db.Query.On_pool.find ~name:"sanctum.count_prunable" pool
        count_prunable_pg_req
        (token_cutoff, token_cutoff, event_cutoff)
    else
      let token_cutoff = rfc3339 token_cutoff in
      Camavel_db.Query.On_pool.find ~name:"sanctum.count_prunable" pool
        count_prunable_sqlite_req
        (token_cutoff, token_cutoff, rfc3339 event_cutoff)
  in
  (Int64.to_int tokens, Int64.to_int events)

let insert_event tx ?token_id ?user_id ?lookup_id ~event ~actor ?detail ?ip
    ~occurred_at () =
  let uid = Option.map Camavel_shared.Ids.User_id.to_string user_id in
  let detail =
    Yojson.Safe.to_string (Option.value ~default:(`Assoc []) detail)
  in
  let event = event_kind_to_string event in
  if is_pg_tx tx then
    Camavel_db.Query.find ~name:"sanctum.insert_event" tx insert_event_pg_req
      ((token_id, uid, lookup_id, event, actor), (detail, ip, occurred_at))
  else
    Camavel_db.Query.find ~name:"sanctum.insert_event" tx
      insert_event_sqlite_req
      ( (token_id, uid, lookup_id, event, actor),
        (detail, ip, rfc3339 occurred_at) )

let revoke_all_for_user tx ~now ~user_id ~reason ~actor ?detail () =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  let reason = revocation_reason_to_string reason in
  let updated =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"sanctum.revoke_all_for_user" tx
        revoke_all_for_user_pg_req (now, reason, uid)
    else
      Camavel_db.Query.collect_list ~name:"sanctum.revoke_all_for_user" tx
        revoke_all_for_user_sqlite_req
        (rfc3339 now, reason, uid)
  in
  List.iter
    (fun (token_id, lookup_id) ->
      ignore
        (insert_event tx ~token_id ~user_id ~lookup_id ~event:Revoked ~actor
           ?detail ~occurred_at:now ()))
    updated;
  updated

let revoke_for_password_reset tx ~now ~user_id =
  let detail =
    `Assoc [ ("reason", `String (revocation_reason_to_string Password_reset)) ]
  in
  ignore
    (revoke_all_for_user tx ~now ~user_id ~reason:Password_reset
       ~actor:"system:password_reset" ~detail ())

let list_events_for_token pool ~token_id ~limit =
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_events_for_token"
      pool list_events_for_token_pg_req (token_id, limit)
    |> List.filter_map event_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list ~name:"sanctum.list_events_for_token"
      pool list_events_for_token_sqlite_req (token_id, limit)
    |> List.filter_map event_of_row_sqlite

let ensure_registered () = ()
