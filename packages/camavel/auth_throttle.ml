type rule = { scope : string; max_attempts : int; window_s : int }
type rate_limited = { scope : string; retry_after_s : int }

type policy = {
  login_per_ip : rule;
  login_per_account : rule;
  register_per_ip : rule;
  reset_request_per_ip : rule;
  reset_request_per_account : rule;
  reset_consume_per_ip : rule;
}

let default_policy =
  {
    login_per_ip = { scope = "login:ip"; max_attempts = 20; window_s = 60 };
    login_per_account =
      { scope = "login:acct"; max_attempts = 5; window_s = 300 };
    register_per_ip =
      { scope = "register:ip"; max_attempts = 10; window_s = 300 };
    reset_request_per_ip =
      { scope = "reset_req:ip"; max_attempts = 10; window_s = 900 };
    reset_request_per_account =
      { scope = "reset_req:acct"; max_attempts = 3; window_s = 900 };
    reset_consume_per_ip =
      { scope = "reset_consume:ip"; max_attempts = 10; window_s = 900 };
  }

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

let derive_bucket_key ~app_key ~scope ~subject =
  let subkey =
    Secret.derive_subkey app_key ~context:"camavel.auth.throttle.v1"
      ~bytes_len:32
  in
  let normalized = String.lowercase_ascii (String.trim subject) in
  let mac = Digestif.SHA256.(hmac_string ~key:subkey normalized |> to_hex) in
  scope ^ ":" ^ mac

let hit_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Throttle.hit_pg"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string string)
      ->! Caqti_type.(t2 int32 string))
      @@ "INSERT INTO auth_rate_buckets (bucket_key, attempts, reset_at) \
          VALUES (?, 1, ?::text::timestamptz) ON CONFLICT (bucket_key) DO \
          UPDATE SET attempts = CASE WHEN auth_rate_buckets.reset_at <= \
          ?::text::timestamptz THEN 1 ELSE auth_rate_buckets.attempts + 1 END, \
          reset_at = CASE WHEN auth_rate_buckets.reset_at <= \
          ?::text::timestamptz THEN EXCLUDED.reset_at ELSE \
          auth_rate_buckets.reset_at END RETURNING attempts, to_char(reset_at \
          AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')")

let hit_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Throttle.hit_sqlite"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string string)
      ->! Caqti_type.(t2 int32 string))
      @@ "INSERT INTO auth_rate_buckets (bucket_key, attempts, reset_at) \
          VALUES (?, 1, ?) ON CONFLICT (bucket_key) DO UPDATE SET attempts = \
          CASE WHEN auth_rate_buckets.reset_at <= ? THEN 1 ELSE \
          auth_rate_buckets.attempts + 1 END, reset_at = CASE WHEN \
          auth_rate_buckets.reset_at <= ? THEN excluded.reset_at ELSE \
          auth_rate_buckets.reset_at END RETURNING attempts, reset_at")

let peek_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Throttle.peek_pg"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t2 int32 string))
      @@ "SELECT attempts, to_char(reset_at AT TIME ZONE 'UTC', \
          'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM auth_rate_buckets WHERE \
          bucket_key = ?")

let peek_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Throttle.peek_sqlite"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.(t2 int32 string))
      @@ "SELECT attempts, reset_at FROM auth_rate_buckets WHERE bucket_key = ?")

let clear_bucket_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel.Auth.Throttle.clear_bucket"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "DELETE FROM auth_rate_buckets WHERE bucket_key = ?")

let prune_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Throttle.prune_pg"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM auth_rate_buckets WHERE reset_at <= ?::text::timestamptz \
          RETURNING bucket_key")

let prune_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Throttle.prune_sqlite"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM auth_rate_buckets WHERE reset_at <= ? RETURNING \
          bucket_key")

let hit_tx tx ~app_key ~now ~rule ~subject =
  if rule.max_attempts <= 0 || rule.window_s <= 0 then
    invalid_arg
      "Camavel.Auth.Throttle.hit: max_attempts and window_s must be positive";
  let key = derive_bucket_key ~app_key ~scope:rule.scope ~subject in
  let now_str = rfc3339 now in
  let next_reset = add_seconds now rule.window_s in
  let next_reset_str = rfc3339 next_reset in
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> hit_pg_req
    | Camavel_db.Dialect.Sqlite -> hit_sqlite_req
  in
  let attempts_i32, reset_at_str =
    Camavel_db.Query.find ~name:"auth_throttle.hit" tx req
      (key, next_reset_str, now_str, now_str)
  in
  let attempts = Int32.to_int attempts_i32 in
  if attempts <= rule.max_attempts then
    Ok (rule.max_attempts - attempts, key, reset_at_str)
  else
    let retry_after_s =
      match parse_ptime reset_at_str with
      | Some reset_pt ->
          let diff = Ptime.to_float_s reset_pt -. Ptime.to_float_s now in
          max 1 (int_of_float (Float.ceil diff))
      | None -> max 1 rule.window_s
    in
    Error (`Rate_limited { scope = rule.scope; retry_after_s })

let hit pool ~app_key ~now ~rule ~subject =
  let res =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (hit_tx tx ~app_key ~now ~rule ~subject)))
  in
  Result.map (fun (remaining, _, _) -> remaining) res

let refund_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Throttle.refund_pg"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE auth_rate_buckets SET attempts = attempts - 1 WHERE \
          bucket_key = ? AND reset_at = ?::text::timestamptz AND attempts > 0")

let refund_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Throttle.refund_sqlite"
    ~module_path:"packages/camavel/auth_throttle.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit)
      @@ "UPDATE auth_rate_buckets SET attempts = attempts - 1 WHERE \
          bucket_key = ? AND reset_at = ? AND attempts > 0")

let reserve_login pool ~app_key ~now ~account_scope rules =
  Camavel_db.Tx.transaction pool (fun tx ->
      let refund_req =
        match Camavel_db.Tx.dialect tx with
        | Postgres -> refund_pg_req
        | Sqlite -> refund_sqlite_req
      in
      let rec reserve acc = function
        | [] ->
            Ok
              (fun () ->
                Result.get_ok
                  (Camavel_db.Tx.transaction pool (fun tx ->
                       List.iter
                         (fun (scope, key, reset) ->
                           if scope = account_scope then
                             Camavel_db.Query.exec tx clear_bucket_req key
                           else Camavel_db.Query.exec tx refund_req (key, reset))
                         (List.rev acc);
                       Ok ())))
        | (rule, subject) :: tail -> (
            match hit_tx tx ~app_key ~now ~rule ~subject with
            | Error _ as e -> e
            | Ok (_, key, reset) ->
                reserve ((rule.scope, key, reset) :: acc) tail)
      in
      reserve [] rules)

let check_many pool ~app_key ~now rules =
  let strictest = ref None in
  List.iter
    (fun (rule, subject) ->
      match hit pool ~app_key ~now ~rule ~subject with
      | Ok _ -> ()
      | Error (`Rate_limited rl) -> (
          match !strictest with
          | None -> strictest := Some rl
          | Some prev ->
              if rl.retry_after_s > prev.retry_after_s then strictest := Some rl
          ))
    rules;
  match !strictest with None -> Ok () | Some rl -> Error (`Rate_limited rl)

let peek_one pool ~app_key ~now ~rule ~subject =
  if rule.max_attempts <= 0 || rule.window_s <= 0 then
    invalid_arg
      "Camavel.Auth.Throttle.peek_many: max_attempts and window_s must be \
       positive";
  let key = derive_bucket_key ~app_key ~scope:rule.scope ~subject in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> peek_pg_req
    | Camavel_db.Dialect.Sqlite -> peek_sqlite_req
  in
  match
    Camavel_db.Query.On_pool.find_opt ~name:"auth_throttle.peek" pool req key
  with
  | None -> Ok ()
  | Some (attempts_i32, reset_at_str) -> (
      let attempts = Int32.to_int attempts_i32 in
      match parse_ptime reset_at_str with
      | Some reset_pt when Ptime.compare reset_pt now <= 0 -> Ok ()
      | Some reset_pt when attempts >= rule.max_attempts ->
          let diff = Ptime.to_float_s reset_pt -. Ptime.to_float_s now in
          let retry_after_s = max 1 (int_of_float (Float.ceil diff)) in
          Error (`Rate_limited { scope = rule.scope; retry_after_s })
      | _ -> Ok ())

let peek_many pool ~app_key ~now rules =
  let strictest = ref None in
  List.iter
    (fun (rule, subject) ->
      match peek_one pool ~app_key ~now ~rule ~subject with
      | Ok () -> ()
      | Error (`Rate_limited rl) -> (
          match !strictest with
          | None -> strictest := Some rl
          | Some prev ->
              if rl.retry_after_s > prev.retry_after_s then strictest := Some rl
          ))
    rules;
  match !strictest with None -> Ok () | Some rl -> Error (`Rate_limited rl)

let clear_bucket pool ~app_key ~scope ~subject =
  let key = derive_bucket_key ~app_key ~scope ~subject in
  Camavel_db.Query.On_pool.exec ~name:"auth_throttle.clear_bucket" pool
    clear_bucket_req key

let prune_expired pool ~now =
  let now_str = rfc3339 now in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> prune_pg_req
    | Camavel_db.Dialect.Sqlite -> prune_sqlite_req
  in
  List.length
    (Camavel_db.Query.On_pool.collect_list ~name:"auth_throttle.prune" pool req
       now_str)

let with_retry_after_headers (rl : rate_limited)
    (resp : Camavel_http.Response.t) =
  { resp with status = Camavel_http.Status.too_many_requests }
  |> Camavel_http.Response.with_header "Retry-After"
       (string_of_int (max 1 rl.retry_after_s))

let json_429_response (rl : rate_limited) =
  let retry_after = max 1 rl.retry_after_s in
  Camavel_http.Response.json Camavel_http.Status.too_many_requests
    (`Assoc
       [
         ("error", `String "too_many_requests");
         ("scope", `String rl.scope);
         ("retry_after_seconds", `Int retry_after);
         ( "message",
           `String
             (Printf.sprintf
                "Too many attempts. Please try again in %d seconds." retry_after)
         );
       ])
  |> Camavel_http.Response.with_header "Retry-After" (string_of_int retry_after)

let ensure_registered () = ()
