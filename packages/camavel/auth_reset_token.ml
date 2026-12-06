type raw_token = string

type issued = {
  token_id : string;
  user_id : Camavel_shared.Id.User_id.t;
  raw_token : raw_token;
  expires_at : Ptime.t;
}

let default_ttl_s = 3_600
let dummy_digest_64 = String.make 64 '0'
let rng_initialized = Atomic.make false

let ensure_rng () =
  if not (Atomic.get rng_initialized) then
    if Atomic.compare_and_set rng_initialized false true then
      Mirage_crypto_rng_unix.use_default ()

let expose_for_url t = t
let pp_raw_token fmt _ = Format.pp_print_string fmt "<REDACTED>"
let token_hash_sha256 t = Digestif.SHA256.(digest_string t |> to_hex)

let is_valid_b64url s =
  let len = String.length s in
  if len <> 43 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      match s.[i] with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> ()
      | _ -> ok := false
    done;
    !ok

let parse_raw_token raw =
  let trimmed = String.trim raw in
  if not (is_valid_b64url trimmed) then Error `Malformed_token
  else
    match
      Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet trimmed
    with
    | Ok bytes when String.length bytes = 32 -> Ok trimmed
    | _ -> Error `Malformed_token

let generate_raw_token () =
  ensure_rng ();
  let bytes = Mirage_crypto_rng.generate 32 in
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet bytes

let generate_uuid_v4 () =
  ensure_rng ();
  let b = Bytes.of_string (Mirage_crypto_rng.generate 16) in
  Bytes.set_uint8 b 6 (Bytes.get_uint8 b 6 land 0x0f lor 0x40);
  Bytes.set_uint8 b 8 (Bytes.get_uint8 b 8 land 0x3f lor 0x80);
  let hex i = Printf.sprintf "%02x" (Bytes.get_uint8 b i) in
  Printf.sprintf "%s%s%s%s-%s%s-%s%s-%s%s-%s%s%s%s%s%s" (hex 0) (hex 1) (hex 2)
    (hex 3) (hex 4) (hex 5) (hex 6) (hex 7) (hex 8) (hex 9) (hex 10) (hex 11)
    (hex 12) (hex 13) (hex 14) (hex 15)

let rfc3339 pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let parse_ptime raw =
  match Ptime.of_rfc3339 raw with
  | Ok (t, _, _) -> Some t
  | Error _ -> (
      match Ptime.of_rfc3339 (raw ^ "Z") with
      | Ok (t, _, _) -> Some t
      | Error _ -> None)

let add_seconds pt secs =
  match Ptime.Span.of_float_s (float_of_int secs) with
  | None -> pt
  | Some sp -> Option.value ~default:pt (Ptime.add_span pt sp)

let supersede_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Reset_token.supersede_pg"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE password_reset_tokens SET consumed_at = ?::text::timestamptz \
          WHERE user_id = ?::text::uuid AND consumed_at IS NULL")

let supersede_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Reset_token.supersede_sqlite"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE password_reset_tokens SET consumed_at = ? WHERE user_id = ? \
          AND consumed_at IS NULL")

let insert_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Reset_token.insert_pg"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t5 string string string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO password_reset_tokens (id, user_id, token_hash, \
          expires_at, created_at) VALUES (?::text::uuid, ?::text::uuid, ?, \
          ?::text::timestamptz, ?::text::timestamptz)")

let insert_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Reset_token.insert_sqlite"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t5 string string string string string) ->. Caqti_type.unit)
      @@ "INSERT INTO password_reset_tokens (id, user_id, token_hash, \
          expires_at, created_at) VALUES (?, ?, ?, ?, ?)")

let lookup_row_type =
  Caqti_type.(t5 string string string string (option string))

let find_by_hash_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Reset_token.find_by_hash_pg"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? lookup_row_type)
      @@ "SELECT id::text, user_id::text, token_hash, to_char(expires_at AT \
          TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), \
          to_char(consumed_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM password_reset_tokens \
          WHERE token_hash = ?")

let find_by_hash_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Reset_token.find_by_hash_sqlite"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? lookup_row_type)
      @@ "SELECT id, user_id, token_hash, expires_at, consumed_at FROM \
          password_reset_tokens WHERE token_hash = ?")

let consume_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Reset_token.consume_pg"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? Caqti_type.string)
      @@ "UPDATE password_reset_tokens SET consumed_at = ?::text::timestamptz \
          WHERE id = ?::text::uuid AND consumed_at IS NULL AND expires_at > \
          ?::text::timestamptz RETURNING id::text")

let consume_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Reset_token.consume_sqlite"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string string) ->? Caqti_type.string)
      @@ "UPDATE password_reset_tokens SET consumed_at = ? WHERE id = ? AND \
          consumed_at IS NULL AND expires_at > ? RETURNING id")

let prune_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Reset_token.prune_pg"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM password_reset_tokens WHERE expires_at <= \
          ?::text::timestamptz OR consumed_at IS NOT NULL RETURNING id::text")

let prune_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Reset_token.prune_sqlite"
    ~module_path:"packages/camavel/auth_reset_token.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM password_reset_tokens WHERE expires_at <= ? OR \
          consumed_at IS NOT NULL RETURNING id")

let issue_tx tx ~now ?(ttl_s = default_ttl_s) ~user_id () =
  if ttl_s <= 0 then
    invalid_arg "Camavel.Auth.Reset_token.issue_tx: ttl_s must be positive";
  let uid = Camavel_shared.Id.User_id.to_string user_id in
  let now_str = rfc3339 now in
  let expires_at = add_seconds now ttl_s in
  let expires_str = rfc3339 expires_at in
  let sup_req, ins_req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> (supersede_pg_req, insert_pg_req)
    | Camavel_db.Dialect.Sqlite -> (supersede_sqlite_req, insert_sqlite_req)
  in
  Camavel_db.Query.exec ~name:"reset_token.supersede" tx sup_req (now_str, uid);
  let token_id = generate_uuid_v4 () in
  let raw_token = generate_raw_token () in
  let hash_hex = token_hash_sha256 raw_token in
  Camavel_db.Query.exec ~name:"reset_token.insert" tx ins_req
    (token_id, uid, hash_hex, expires_str, now_str);
  { token_id; user_id; raw_token; expires_at }

let verify_and_consume_tx tx ~now raw_str =
  match parse_raw_token raw_str with
  | Error `Malformed_token ->
      let dummy = Digestif.SHA256.(digest_string raw_str |> to_hex) in
      ignore (Eqaf.equal dummy dummy_digest_64);
      Error `Invalid_or_expired_token
  | Ok parsed -> (
      let candidate_hash = token_hash_sha256 parsed in
      let find_req, consume_req =
        match Camavel_db.Tx.dialect tx with
        | Camavel_db.Dialect.Postgres -> (find_by_hash_pg_req, consume_pg_req)
        | Camavel_db.Dialect.Sqlite ->
            (find_by_hash_sqlite_req, consume_sqlite_req)
      in
      match
        Camavel_db.Query.find_opt ~name:"reset_token.find_by_hash" tx find_req
          candidate_hash
      with
      | None ->
          ignore (Eqaf.equal candidate_hash dummy_digest_64);
          Error `Invalid_or_expired_token
      | Some (row_id, uid_s, stored_hash, expires_str, consumed_at) -> (
          let hash_matches =
            String.length candidate_hash = String.length stored_hash
            && Eqaf.equal candidate_hash stored_hash
          in
          let not_expired =
            match parse_ptime expires_str with
            | Some exp -> Ptime.compare exp now > 0
            | None -> false
          in
          if not (hash_matches && Option.is_none consumed_at && not_expired)
          then Error `Invalid_or_expired_token
          else
            let now_str = rfc3339 now in
            match
              Camavel_db.Query.find_opt ~name:"reset_token.consume" tx
                consume_req (now_str, row_id, now_str)
            with
            | None -> Error `Invalid_or_expired_token
            | Some _ -> (
                match Camavel_shared.Id.User_id.of_string uid_s with
                | Ok uid -> Ok uid
                | Error _ -> Error `Invalid_or_expired_token)))

let prune_expired_or_consumed pool ~now =
  let now_str = rfc3339 now in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> prune_pg_req
    | Camavel_db.Dialect.Sqlite -> prune_sqlite_req
  in
  List.length
    (Camavel_db.Query.On_pool.collect_list ~name:"reset_token.prune" pool req
       now_str)

let ensure_registered () = ()
