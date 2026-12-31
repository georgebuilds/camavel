type driver_kind = Cookie_aead | Database | In_memory

let driver_kind_to_string = function
  | Cookie_aead -> "cookie"
  | Database -> "database"
  | In_memory -> "memory"

let driver_kind_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "database" -> Ok Database
  | "cookie" -> Ok Cookie_aead
  | "memory" -> Ok In_memory
  | other ->
      Error
        (Printf.sprintf
           "SESSION_DRIVER must be database, cookie, or memory (got %S)" other)

type ttl_policy = {
  idle_ttl_s : int;
  absolute_ttl_s : int;
  remember_idle_ttl_s : int;
  remember_absolute_ttl_s : int;
}

let default_ttl_policy =
  {
    idle_ttl_s = 7_200;
    absolute_ttl_s = 86_400;
    remember_idle_ttl_s = 2_592_000;
    remember_absolute_ttl_s = 2_592_000;
  }

let validate_policy p =
  if
    p.idle_ttl_s <= 0 || p.absolute_ttl_s <= 0 || p.remember_idle_ttl_s <= 0
    || p.remember_absolute_ttl_s <= 0
  then
    invalid_arg
      "Camavel_http.Session_store: all TTL values in ttl_policy must be \
       positive"

let effective_ttls policy session =
  if Session.remember_me session then
    (policy.remember_idle_ttl_s, policy.remember_absolute_ttl_s)
  else (policy.idle_ttl_s, policy.absolute_ttl_s)

let effective_remaining_ttl_s policy ~now_s session =
  let idle_ttl, abs_ttl = effective_ttls policy session in
  let created = Session.created_at_s session in
  let abs_remaining =
    int_of_float (Float.floor (created +. float_of_int abs_ttl -. now_s))
  in
  min idle_ttl abs_remaining

let rfc3339_of_float s =
  let pt = Option.value ~default:Ptime.epoch (Ptime.of_float_s s) in
  Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let rfc3339_of_ptime pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let float_of_rfc3339 raw =
  match Ptime.of_rfc3339 raw with
  | Ok (t, _, _) -> Some (Ptime.to_float_s t)
  | Error _ -> (
      match Ptime.of_rfc3339 (raw ^ "Z") with
      | Ok (t, _, _) -> Some (Ptime.to_float_s t)
      | Error _ -> None)

let should_omit_persist session =
  Session.is_invalidated session
  && Option.is_none (Session.principal session)
  && Session.peek_flash session = []
  && Session.peek_errors session = []

let load_row_type =
  let open Caqti_type in
  t2
    (t6 string (option string) string string string string)
    (t3 (option string) (option string) (option string))

let load_session_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.load_session_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? load_row_type)
      @@ "SELECT s.id, s.user_id::text, s.csrf_secret, s.payload::text, \
          to_char(s.last_active_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), to_char(s.expires_at AT TIME \
          ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'), u.id::text, \
          u.email, to_char(u.email_verified_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM sessions s LEFT JOIN users \
          u ON u.id = s.user_id WHERE s.id = ?")

let load_session_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.load_session_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? load_row_type)
      @@ "SELECT s.id, s.user_id, s.csrf_secret, s.payload, s.last_active_at, \
          s.expires_at, u.id, u.email, u.email_verified_at FROM sessions s \
          LEFT JOIN users u ON u.id = s.user_id WHERE s.id = ?")

let upsert_session_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.upsert_session_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string (option string) string string string string)
      ->. Caqti_type.unit
      @@ "INSERT INTO sessions (id, user_id, csrf_secret, payload, \
          last_active_at, expires_at) VALUES (?, ?::text::uuid, ?, \
          ?::text::jsonb, ?::text::timestamptz, ?::text::timestamptz) ON \
          CONFLICT (id) DO UPDATE SET user_id = EXCLUDED.user_id, csrf_secret \
          = EXCLUDED.csrf_secret, payload = EXCLUDED.payload, last_active_at = \
          EXCLUDED.last_active_at, expires_at = EXCLUDED.expires_at")

let upsert_session_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.upsert_session_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string (option string) string string string string)
      ->. Caqti_type.unit
      @@ "INSERT INTO sessions (id, user_id, csrf_secret, payload, \
          last_active_at, expires_at) VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT \
          (id) DO UPDATE SET user_id = excluded.user_id, csrf_secret = \
          excluded.csrf_secret, payload = excluded.payload, last_active_at = \
          excluded.last_active_at, expires_at = excluded.expires_at")

let refresh_session_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.refresh_session_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 (option string) string string string string string)
      ->? Caqti_type.string
      @@ "UPDATE sessions SET user_id = ?::text::uuid, csrf_secret = ?, \
          payload = ?::text::jsonb, last_active_at = ?::text::timestamptz, \
          expires_at = ?::text::timestamptz WHERE id = ? RETURNING id")

let refresh_session_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.refresh_session_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 (option string) string string string string string)
      ->? Caqti_type.string
      @@ "UPDATE sessions SET user_id = ?, csrf_secret = ?, payload = ?, \
          last_active_at = ?, expires_at = ? WHERE id = ? RETURNING id")

let delete_session_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel_http.Session_store.delete_session"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "DELETE FROM sessions WHERE id = ?")

let revoke_user_all_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.revoke_user_all_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE user_id = ?::text::uuid RETURNING id")

let revoke_user_all_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.revoke_user_all_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE user_id = ? RETURNING id")

let revoke_user_except_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.revoke_user_except_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE user_id = ?::text::uuid AND id <> ? \
          RETURNING id")

let revoke_user_except_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.revoke_user_except_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE user_id = ? AND id <> ? RETURNING id")

let prune_expired_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Session_store.prune_expired_pg"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE expires_at <= ?::text::timestamptz \
          RETURNING id")

let prune_expired_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Session_store.prune_expired_sqlite"
    ~module_path:"packages/camavel_http/session_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM sessions WHERE expires_at <= ? RETURNING id")

let cookie_aead ~codec ?(policy = default_ttl_policy) ~cookie_name () :
    Session.Store.t =
  validate_policy policy;
  let base =
    Session.Store.cookie_aead ~codec ~ttl_s:policy.idle_ttl_s ~cookie_name
  in
  {
    base with
    load_or_create =
      (fun ~clock ~cookie_value ->
        let now_s = Eio.Time.now clock in
        let s = base.load_or_create ~clock ~cookie_value in
        let idle_ttl, abs_ttl = effective_ttls policy s in
        let created = Session.created_at_s s in
        if now_s -. created > float_of_int abs_ttl || idle_ttl <= 0 then
          Session.Internal.fresh_at ~now_s
        else s);
    persist =
      (fun ~clock s ->
        let now_s = Eio.Time.now clock in
        ignore (Session.drain_retired_token_hashes s);
        if (not (Session.needs_persist s)) || should_omit_persist s then Ok ""
        else
          let rem = effective_remaining_ttl_s policy ~now_s s in
          if rem <= 0 then Ok ""
          else
            match
              Session.Codec.encode codec ~now_s ~ttl_s:rem
                ~created_at:(Session.created_at_s s) s
            with
            | Ok value -> Ok value
            | Error (`Cookie_too_large n) -> Error (`Cookie_too_large n));
  }

type mem_entry = {
  snapshot : Session.t;
  last_active_s : float;
  expires_at_s : float;
}

let in_memory ?(policy = default_ttl_policy) ?(cookie_name = "camavel_session")
    () : Session.Store.t =
  validate_policy policy;
  let mutex = Eio.Mutex.create () in
  let table : (string, mem_entry) Hashtbl.t = Hashtbl.create 32 in
  {
    Session.Store.backend_name = "in_memory";
    cookie_name;
    ttl_s = policy.idle_ttl_s;
    load_or_create =
      (fun ~clock ~cookie_value ->
        let now_s = Eio.Time.now clock in
        Eio.Mutex.use_rw ~protect:true mutex (fun () ->
            match cookie_value with
            | Some raw when String.length raw > 0 -> (
                let key = Session.sha256_token raw in
                match Hashtbl.find_opt table key with
                | Some entry ->
                    let s = entry.snapshot in
                    let idle_ttl, abs_ttl = effective_ttls policy s in
                    let created = Session.created_at_s s in
                    if
                      now_s >= entry.expires_at_s
                      || now_s -. entry.last_active_s > float_of_int idle_ttl
                      || now_s -. created > float_of_int abs_ttl
                    then (
                      Hashtbl.remove table key;
                      Session.Internal.fresh_at ~now_s)
                    else Session.Internal.clone_as_loaded s
                | None -> Session.Internal.fresh_at ~now_s)
            | _ -> Session.Internal.fresh_at ~now_s));
    persist =
      (fun ~clock s ->
        let now_s = Eio.Time.now clock in
        Eio.Mutex.use_rw ~protect:true mutex (fun () ->
            if not (Session.needs_persist s) then Ok ""
            else
              let retired = Session.drain_retired_token_hashes s in
              List.iter (fun h -> Hashtbl.remove table h) retired;
              if
                Session.loaded_from_store s
                && retired = []
                && not (Hashtbl.mem table (Session.sha256_token (Session.id s)))
              then Ok ""
              else if should_omit_persist s then (
                Hashtbl.remove table (Session.sha256_token (Session.id s));
                Ok "")
              else
                let idle_ttl, abs_ttl = effective_ttls policy s in
                let created = Session.created_at_s s in
                let expires_at_s =
                  min
                    (created +. float_of_int abs_ttl)
                    (now_s +. float_of_int idle_ttl)
                in
                let snap = Session.Internal.clone s in
                Hashtbl.replace table
                  (Session.sha256_token (Session.id s))
                  { snapshot = snap; last_active_s = now_s; expires_at_s };
                Ok (Session.id s)));
  }

let delete_stale_row pool token_hash =
  try
    Camavel_db.Query.On_pool.exec ~name:"session_store.delete_stale" pool
      delete_session_req token_hash
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | _ -> ()

let database ~pool ?(policy = default_ttl_policy)
    ?(cookie_name = "camavel_session") () : Session.Store.t =
  validate_policy policy;
  let load_req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> load_session_pg_req
    | Camavel_db.Dialect.Sqlite -> load_session_sqlite_req
  in
  let refresh_req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> refresh_session_pg_req
    | Camavel_db.Dialect.Sqlite -> refresh_session_sqlite_req
  in
  let upsert_req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> upsert_session_pg_req
    | Camavel_db.Dialect.Sqlite -> upsert_session_sqlite_req
  in
  {
    Session.Store.backend_name = "database";
    cookie_name;
    ttl_s = policy.idle_ttl_s;
    load_or_create =
      (fun ~clock ~cookie_value ->
        let now_s = Eio.Time.now clock in
        match cookie_value with
        | Some raw when String.length raw > 0 -> (
            let token_hash = Session.sha256_token raw in
            match
              Camavel_db.Query.On_pool.find_opt ~name:"session_store.load" pool
                load_req token_hash
            with
            | None -> Session.Internal.fresh_at ~now_s
            | Some
                ( ( _stored_hash,
                    row_user_id,
                    csrf_secret,
                    payload_str,
                    last_active_str,
                    expires_at_str ),
                  (joined_uid, joined_email, joined_verified_at) ) -> (
                let orphaned_user =
                  Option.is_some row_user_id && Option.is_none joined_uid
                in
                let principal_res =
                  match (row_user_id, joined_uid, joined_email) with
                  | None, _, _ -> Ok None
                  | Some _, Some uid_s, Some email -> (
                      match Camavel_shared.Id.User_id.of_string uid_s with
                      | Ok user_id ->
                          Ok
                            (Some
                               {
                                 Session.Principal.user_id;
                                 email;
                                 email_verified_at = joined_verified_at;
                               })
                      | Error _ -> Error "invalid user id")
                  | Some _, _, _ -> Error "orphaned user"
                in
                let parsed_ts =
                  match
                    ( float_of_rfc3339 last_active_str,
                      float_of_rfc3339 expires_at_str )
                  with
                  | Some la, Some ex -> Some (la, ex)
                  | _ -> None
                in
                let parsed_payload =
                  match (parsed_ts, Yojson.Safe.from_string payload_str) with
                  | Some (last_active_s, _), json ->
                      Session.Internal.payload_of_yojson
                        ~default_created_at_s:last_active_s json
                  | None, _ -> Error "invalid timestamp"
                  | exception Yojson.Json_error msg -> Error msg
                in
                match
                  (orphaned_user, principal_res, parsed_ts, parsed_payload)
                with
                | ( false,
                    Ok principal,
                    Some (last_active_s, expires_at_s),
                    Ok (created_at_s, remember_me, data, flash, errors) ) ->
                    let idle_ttl, abs_ttl =
                      if remember_me then
                        ( policy.remember_idle_ttl_s,
                          policy.remember_absolute_ttl_s )
                      else (policy.idle_ttl_s, policy.absolute_ttl_s)
                    in
                    let expired =
                      now_s >= expires_at_s
                      || now_s -. last_active_s > float_of_int idle_ttl
                      || now_s -. created_at_s > float_of_int abs_ttl
                    in
                    if expired then (
                      delete_stale_row pool token_hash;
                      Session.Internal.fresh_at ~now_s)
                    else
                      Session.Internal.rehydrate ~id:raw ~csrf_secret ~principal
                        ~data ~flash ~errors ~created_at_s ~remember_me
                | _ ->
                    delete_stale_row pool token_hash;
                    Session.Internal.fresh_at ~now_s))
        | _ -> Session.Internal.fresh_at ~now_s);
    persist =
      (fun ~clock s ->
        if not (Session.needs_persist s) then Ok ""
        else
          let now_s = Eio.Time.now clock in
          let retired = Session.drain_retired_token_hashes s in
          let current_hash = Session.sha256_token (Session.id s) in
          let omit = should_omit_persist s in
          try
            Camavel_db.Tx.transaction pool (fun tx ->
                List.iter
                  (fun old_hash ->
                    Camavel_db.Query.exec ~name:"session_store.delete_retired"
                      tx delete_session_req old_hash)
                  retired;
                if omit then (
                  Camavel_db.Query.exec ~name:"session_store.delete_invalidated"
                    tx delete_session_req current_hash;
                  Ok "")
                else
                  let idle_ttl, abs_ttl = effective_ttls policy s in
                  let created_s = Session.created_at_s s in
                  let expires_at_s =
                    min
                      (created_s +. float_of_int abs_ttl)
                      (now_s +. float_of_int idle_ttl)
                  in
                  let user_id_opt =
                    Option.map
                      (fun (p : Session.Principal.t) ->
                        Camavel_shared.Id.User_id.to_string p.user_id)
                      (Session.principal s)
                  in
                  let payload_json =
                    Session.Internal.payload_to_yojson s
                    |> Yojson.Safe.to_string
                  in
                  if Session.loaded_from_store s && retired = [] then
                    match
                      Camavel_db.Query.find_opt ~name:"session_store.refresh" tx
                        refresh_req
                        ( user_id_opt,
                          Session.csrf_secret s,
                          payload_json,
                          rfc3339_of_float now_s,
                          rfc3339_of_float expires_at_s,
                          current_hash )
                    with
                    | None -> Ok ""
                    | Some _ -> Ok (Session.id s)
                  else (
                    Camavel_db.Query.exec ~name:"session_store.upsert" tx
                      upsert_req
                      ( current_hash,
                        user_id_opt,
                        Session.csrf_secret s,
                        payload_json,
                        rfc3339_of_float now_s,
                        rfc3339_of_float expires_at_s );
                    Ok (Session.id s)))
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (`Store_error (Printexc.to_string exn)));
  }

let revoke_user_sessions_tx ?except_token_hash tx ~user_id =
  let uid = Camavel_shared.Id.User_id.to_string user_id in
  let deleted =
    match (Camavel_db.Tx.dialect tx, except_token_hash) with
    | Camavel_db.Dialect.Postgres, None ->
        Camavel_db.Query.collect_list ~name:"session_store.revoke_user_all_pg"
          tx revoke_user_all_pg_req uid
    | Camavel_db.Dialect.Sqlite, None ->
        Camavel_db.Query.collect_list
          ~name:"session_store.revoke_user_all_sqlite" tx
          revoke_user_all_sqlite_req uid
    | Camavel_db.Dialect.Postgres, Some keep_hash ->
        Camavel_db.Query.collect_list
          ~name:"session_store.revoke_user_except_pg" tx
          revoke_user_except_pg_req (uid, keep_hash)
    | Camavel_db.Dialect.Sqlite, Some keep_hash ->
        Camavel_db.Query.collect_list
          ~name:"session_store.revoke_user_except_sqlite" tx
          revoke_user_except_sqlite_req (uid, keep_hash)
  in
  List.length deleted

let revoke_user_sessions ?except_token_hash pool ~user_id =
  match
    Camavel_db.Tx.transaction pool (fun tx ->
        Ok (revoke_user_sessions_tx ?except_token_hash tx ~user_id))
  with
  | Ok n -> n
  | Error () -> 0

let prune_expired pool ~now =
  let now_str = rfc3339_of_ptime now in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> prune_expired_pg_req
    | Camavel_db.Dialect.Sqlite -> prune_expired_sqlite_req
  in
  List.length
    (Camavel_db.Query.On_pool.collect_list ~name:"session_store.prune_expired"
       pool req now_str)

let ensure_registered () = ()

module Driver = struct
  module type S = sig
    type driver

    val backend_name : string
    val to_store : driver -> Session.Store.t
  end

  let fresh_at ~now_s = Session.Internal.fresh_at ~now_s
  let should_omit_persist = should_omit_persist
  let effective_remaining_ttl_s = effective_remaining_ttl_s
  let encode_payload_json = Session.Internal.payload_to_yojson

  let rehydrate ~id ~csrf_secret ~principal ~default_created_at_s json =
    match Session.Internal.payload_of_yojson ~default_created_at_s json with
    | Error _ as err -> err
    | Ok (created_at_s, remember_me, data, flash, errors) ->
        Ok
          (Session.Internal.rehydrate ~id ~csrf_secret ~principal ~data ~flash
             ~errors ~created_at_s ~remember_me)

  let make ~backend_name ~cookie_name ?(policy = default_ttl_policy)
      ~load_or_create ~persist () : Session.Store.t =
    let trimmed_backend = String.trim backend_name in
    if String.length trimmed_backend = 0 then
      invalid_arg
        "Camavel_http.Session_store.Driver.make: backend_name cannot be empty";
    if String.length (String.trim cookie_name) = 0 then
      invalid_arg
        "Camavel_http.Session_store.Driver.make: cookie_name cannot be empty";
    validate_policy policy;
    {
      Session.Store.backend_name = trimmed_backend;
      cookie_name;
      ttl_s = policy.idle_ttl_s;
      load_or_create;
      persist;
    }
end

exception Unavailable of string

let () =
  Printexc.register_printer (function
    | Unavailable reason -> Some ("Session store unavailable: " ^ reason)
    | _ -> None)

(* The response does not set or clear the session cookie, so the visitor stays
   signed in when the store returns. *)
let unavailable_response req =
  let headers =
    Headers.of_list
      [ ("Retry-After", "5"); ("Cache-Control", "no-store, private") ]
  in
  if Request.prefers_json req then
    Response.json ~headers Status.service_unavailable
      (`Assoc [ ("error", `String "session_store_unavailable") ])
  else
    Response.text ~headers Status.service_unavailable
      "The service is temporarily unavailable. Please try again."

module Middleware = struct
  let session_key : Session.t Request.Attr.key =
    Request.Attr.create_key ~name:"camavel.http.session" ()

  let get_session req = Request.attr session_key req

  let require_session req =
    match get_session req with
    | Some s -> s
    | None ->
        failwith
          "Camavel_http.Session_store.Middleware.require_session: session \
           attribute is missing"

  let wrap ~(store : Session.Store.t) ~clock ~secure_cookies
      ?(policy = default_ttl_policy) ?(skip_persist = fun _ -> false) next req =
    let cookie_value = Request.cookie req store.cookie_name in
    match store.load_or_create ~clock ~cookie_value with
    | exception Unavailable _ -> unavailable_response req
    | session -> (
        let req_with_session = Request.with_attr session_key session req in
        let resp = next req_with_session in
        if skip_persist req || not (Session.needs_persist session) then resp
        else
          let omit = should_omit_persist session in
          let is_secure = secure_cookies || Trusted_proxy.is_https req in
          match store.persist ~clock session with
          | Error _ ->
              Response.text Status.internal_server_error
                "Failed to persist session"
          | Ok "" when not omit ->
              (* The row is gone. Another request may have already given this
                 browser a newer session, so leave its cookies alone. *)
              resp
          | Ok cookie_val ->
              let session_cookie =
                if omit then
                  Session.clear_cookie_header ~cookie_name:store.cookie_name
                    ~secure:is_secure
                else
                  let now_s = Eio.Time.now clock in
                  let max_age_s =
                    max 1 (effective_remaining_ttl_s policy ~now_s session)
                  in
                  Session.cookie_header ~cookie_name:store.cookie_name
                    ~max_age_s ~secure:is_secure cookie_val
              in
              resp
              |> Response.add_set_cookie session_cookie
              |> Response.add_set_cookie
                   (Csrf.xsrf_cookie_header ~secure:is_secure session))
end
