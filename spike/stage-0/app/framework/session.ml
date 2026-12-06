module Principal = struct
  type t = {
    user_id : Shared.Ids.User_id.t;
    email : string;
    email_verified_at : string option;
  }
end

module Verified_principal = struct
  type t = {
    principal : Principal.t;
    verified_at : string;
  }

  let of_principal (p : Principal.t) =
    match p.email_verified_at with
    | Some ts -> Some { principal = p; verified_at = ts }
    | None -> None

  let to_principal v = v.principal
  let verified_at v = v.verified_at
end

module Flash = struct
  type level = [ `Success | `Error | `Info | `Warning ]
  type t = (string * Yojson.Safe.t) list
end

type t = {
  mutable raw_token : string;
  mutable csrf_secret : string;
  mutable principal : Principal.t option;
  mutable flash : Flash.t;
  mutable errors : (string * Domain.Validation.Field_errors.t) list;
  mutable rotated : bool;
}

let cookie_name = "laravel_ml_session"

let cookie_header ~secure raw_token =
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "%s=%s; Path=/; HttpOnly; SameSite=Lax%s" cookie_name raw_token sec

let sha256_token s = Digestif.SHA256.(digest_string s |> to_hex)

let csrf_secret s = s.csrf_secret
let principal s = s.principal
let set_principal s p = s.principal <- p
let rotate_id s = s.rotated <- true

let put_flash s ~key value =
  let rest = List.filter (fun (k, _) -> not (String.equal k key)) s.flash in
  s.flash <- rest @ [ (key, value) ]

let pop_flash s =
  let cur = s.flash in
  s.flash <- [];
  cur

let put_errors s ~bag errs =
  let rest = List.filter (fun (b, _) -> not (String.equal b bag)) s.errors in
  s.errors <- rest @ [ (bag, errs) ]

let pop_errors s =
  let cur = s.errors in
  s.errors <- [];
  cur

let rng_initialized = Atomic.make false

let ensure_rng () =
  if not (Atomic.get rng_initialized) then (
    Mirage_crypto_rng_unix.use_default ();
    Atomic.set rng_initialized true)

let random_hex bytes_len =
  ensure_rng ();
  let raw = Mirage_crypto_rng.generate bytes_len in
  let buf = Buffer.create (bytes_len * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    raw;
  Buffer.contents buf

let serialize_payload s =
  let errors_json =
    `Assoc
      (List.map
         (fun (bag, errs) ->
           let fields =
             Domain.Validation.Field_errors.to_assoc errs
             |> List.map (fun (k, msgs) -> (k, `List (List.map (fun m -> `String m) msgs)))
           in
           (bag, `Assoc fields))
         s.errors)
  in
  let payload =
    `Assoc [ ("flash", `Assoc s.flash); ("errors", errors_json) ]
  in
  Yojson.Safe.to_string payload

let deserialize_payload raw =
  try
    match Yojson.Safe.from_string raw with
    | `Assoc kvs ->
        let flash =
          match List.assoc_opt "flash" kvs with
          | Some (`Assoc f) -> f
          | _ -> []
        in
        let errors =
          match List.assoc_opt "errors" kvs with
          | Some (`Assoc bags) ->
              List.filter_map
                (fun (bag, v) ->
                  match v with
                  | `Assoc fields ->
                      let fe =
                        List.fold_left
                          (fun acc (field, msgs_json) ->
                            match msgs_json with
                            | `List msgs ->
                                List.fold_left
                                  (fun acc2 m ->
                                    match m with
                                    | `String s -> Domain.Validation.Field_errors.add field s acc2
                                    | _ -> acc2)
                                  acc msgs
                            | _ -> acc)
                          Domain.Validation.Field_errors.empty fields
                      in
                      Some (bag, fe)
                  | _ -> None)
                bags
          | _ -> []
        in
        (flash, errors)
    | _ -> ([], [])
  with _ -> ([], [])

let session_row_type =
  Caqti_type.(t5 string string (option string) (option string) (option string))

let find_session_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Session.find_session_pg"
    ~module_path:"app/framework/session.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? session_row_type
      @@ "SELECT s.csrf_secret, s.payload::text, u.id::text, u.email, \
                 to_char(u.email_verified_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') \
          FROM sessions s \
          LEFT JOIN users u ON u.id = s.user_id \
          WHERE s.id = ? AND s.expires_at > now()")

let find_session_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Session.find_session_sqlite"
    ~module_path:"app/framework/session.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? session_row_type
      @@ "SELECT s.csrf_secret, s.payload, u.id, u.email, u.email_verified_at \
          FROM sessions s \
          LEFT JOIN users u ON u.id = s.user_id \
          WHERE s.id = ? AND s.expires_at > strftime('%Y-%m-%dT%H:%M:%fZ', 'now')")

let upsert_session_pg_req =
  Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Session.upsert_session_pg"
    ~module_path:"app/framework/session.ml"
    Caqti_request.Infix.(
      Caqti_type.(t4 string (option string) string string) ->. Caqti_type.unit
      @@ "INSERT INTO sessions (id, user_id, csrf_secret, payload, last_active_at, expires_at) \
          VALUES (?, ?::uuid, ?, ?::jsonb, now(), now() + interval '7 days') \
          ON CONFLICT (id) DO UPDATE SET \
            user_id = EXCLUDED.user_id, \
            csrf_secret = EXCLUDED.csrf_secret, \
            payload = EXCLUDED.payload, \
            last_active_at = now(), \
            expires_at = EXCLUDED.expires_at")

let upsert_session_sqlite_req =
  Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Framework.Session.upsert_session_sqlite"
    ~module_path:"app/framework/session.ml"
    Caqti_request.Infix.(
      Caqti_type.(t4 string (option string) string string) ->. Caqti_type.unit
      @@ "INSERT INTO sessions (id, user_id, csrf_secret, payload, last_active_at, expires_at) \
          VALUES (?, ?, ?, ?, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
                  strftime('%Y-%m-%dT%H:%M:%fZ', 'now', '+7 days')) \
          ON CONFLICT (id) DO UPDATE SET \
            user_id = excluded.user_id, \
            csrf_secret = excluded.csrf_secret, \
            payload = excluded.payload, \
            last_active_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
            expires_at = excluded.expires_at")

let delete_session_req =
  Db.Query_registry.register
    ~dialects:`Both
    ~name:"App.Framework.Session.delete_session"
    ~module_path:"app/framework/session.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->. Caqti_type.unit
      @@ "DELETE FROM sessions WHERE id = ?")

module Store = struct
  type store =
    | In_memory of (string, t) Hashtbl.t
    | Database of Db.Pool.t

  let in_memory () = In_memory (Hashtbl.create 32)
  let db pool = Database pool

  let fresh_session () =
    let raw_token = random_hex 32 in
    let s =
      {
        raw_token;
        csrf_secret = random_hex 32;
        principal = None;
        flash = [];
        errors = [];
        rotated = false;
      }
    in
    (s, raw_token)

  let upsert_db pool ~id_hash s =
    let user_id_opt =
      Option.map (fun (p : Principal.t) -> Shared.Ids.User_id.to_string p.user_id) s.principal
    in
    let payload = serialize_payload s in
    let req =
      match Db.Pool.dialect pool with
      | Db.Postgres -> upsert_session_pg_req
      | Db.Sqlite -> upsert_session_sqlite_req
    in
    Db.query_exec ~name:"session.upsert" pool req (id_hash, user_id_opt, s.csrf_secret, payload)

  let find_db pool ~raw_token =
    let id_hash = sha256_token raw_token in
    let req =
      match Db.Pool.dialect pool with
      | Db.Postgres -> find_session_pg_req
      | Db.Sqlite -> find_session_sqlite_req
    in
    match Db.query_find_opt ~name:"session.find" pool req id_hash with
    | None -> None
    | Some (csrf_secret, payload_raw, uid_opt, email_opt, verified_opt) ->
        let flash, errors = deserialize_payload payload_raw in
        let principal =
          match uid_opt, email_opt with
          | Some uid_s, Some email -> (
              match Shared.Ids.User_id.of_string uid_s with
              | Ok user_id -> Some { Principal.user_id; email; email_verified_at = verified_opt }
              | Error _ -> None)
          | _ -> None
        in
        Some { raw_token; csrf_secret; principal; flash; errors; rotated = false }

  let load_or_create store ~cookie_token =
    match store with
    | In_memory tbl -> (
        match cookie_token with
        | None ->
            let s, raw = fresh_session () in
            Hashtbl.replace tbl (sha256_token raw) s;
            (s, raw)
        | Some raw -> (
            match Hashtbl.find_opt tbl (sha256_token raw) with
            | Some s -> (s, s.raw_token)
            | None ->
                let s, fresh_raw = fresh_session () in
                Hashtbl.replace tbl (sha256_token fresh_raw) s;
                (s, fresh_raw)))
    | Database pool -> (
        match cookie_token with
        | Some raw when String.length raw > 0 -> (
            match find_db pool ~raw_token:raw with
            | Some s -> (s, raw)
            | None ->
                let s, fresh_raw = fresh_session () in
                upsert_db pool ~id_hash:(sha256_token fresh_raw) s;
                (s, fresh_raw))
        | _ ->
            let s, fresh_raw = fresh_session () in
            upsert_db pool ~id_hash:(sha256_token fresh_raw) s;
            (s, fresh_raw))

  let persist store s ~raw_token =
    match store with
    | In_memory tbl ->
        let effective_raw =
          if s.rotated then (
            Hashtbl.remove tbl (sha256_token raw_token);
            let nr = random_hex 32 in
            s.raw_token <- nr;
            s.rotated <- false;
            nr)
          else
            raw_token
        in
        Hashtbl.replace tbl (sha256_token effective_raw) s
    | Database pool ->
        let effective_raw =
          if s.rotated then (
            Db.query_exec ~name:"session.delete" pool delete_session_req
              (sha256_token raw_token);
            let nr = random_hex 32 in
            s.raw_token <- nr;
            s.rotated <- false;
            nr)
          else
            raw_token
        in
        upsert_db pool ~id_hash:(sha256_token effective_raw) s
end
