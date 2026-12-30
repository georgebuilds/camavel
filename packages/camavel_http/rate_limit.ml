type key_decision = [ `Key of string | `Bypass ]
type key_extractor = Request.t -> key_decision

let max_int32_int = Int32.to_int Int32.max_int

let is_valid_rule_name s =
  let len = String.length s in
  if len < 1 || len > 64 then false
  else
    let is_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
    let is_rest = function
      | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '-' -> true
      | _ -> false
    in
    if not (is_start s.[0]) then false
    else
      let rec loop i =
        if i >= len then true else if is_rest s.[i] then loop (i + 1) else false
      in
      loop 1

module Key_by = struct
  let ip ?(proxies = Trusted_proxy.none) () req =
    let client_ip =
      match Request.attr Trusted_proxy.attr_key req with
      | Some resolved -> resolved.client_ip
      | None -> (Trusted_proxy.resolve proxies req).client_ip
    in
    `Key ("ip:" ^ Trusted_proxy.throttle_key client_ip)

  let principal_of_request req =
    match Session_store.Middleware.get_session req with
    | Some session -> Session.principal session
    | None -> None

  let user_or_ip ?(proxies = Trusted_proxy.none) () req =
    match principal_of_request req with
    | Some p -> `Key ("user:" ^ Camavel_shared.Ids.User_id.to_string p.user_id)
    | None -> ip ~proxies () req

  let user_only req =
    match principal_of_request req with
    | Some p -> `Key ("user:" ^ Camavel_shared.Ids.User_id.to_string p.user_id)
    | None -> `Bypass

  let custom fn = fn
end

module Rule = struct
  type t = {
    name : string;
    limit : int;
    window_s : int;
    cost : int;
    key_by : key_extractor;
  }

  let fixed_window ~name ~limit ~window_s ?(cost = 1) ~key_by () =
    if not (is_valid_rule_name name) then
      invalid_arg
        (Printf.sprintf
           "Camavel_http.Rate_limit.Rule.fixed_window: invalid rule name %S \
            (must match ^[a-z0-9][a-z0-9._:-]{0,63}$)"
           name);
    if limit < 1 then
      invalid_arg
        "Camavel_http.Rate_limit.Rule.fixed_window: limit must be >= 1";
    if window_s < 1 then
      invalid_arg
        "Camavel_http.Rate_limit.Rule.fixed_window: window_s must be >= 1";
    if cost < 1 then
      invalid_arg "Camavel_http.Rate_limit.Rule.fixed_window: cost must be >= 1";
    { name; limit; window_s; cost; key_by }

  let per_minute ~name ~limit ~key_by =
    fixed_window ~name ~limit ~window_s:60 ~key_by ()

  let per_hour ~name ~limit ~key_by =
    fixed_window ~name ~limit ~window_s:3600 ~key_by ()
end

type decision = {
  limiter : string;
  allowed : bool;
  limit : int;
  remaining : int;
  reset_epoch_s : int64;
  retry_after_s : int;
}

let rfc3339_of_ptime pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let ptime_of_clock clock =
  let now_f = Eio.Time.now clock in
  match Ptime.of_float_s now_f with Some pt -> pt | None -> Ptime.epoch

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

let derive_bucket_key ?hmac_subkey ~limiter ~actor_key () =
  let digest_hex =
    match hmac_subkey with
    | Some key when String.length key > 0 ->
        Digestif.SHA256.(hmac_string ~key actor_key |> to_hex)
    | _ -> Digestif.SHA256.(digest_string actor_key |> to_hex)
  in
  limiter ^ ":" ^ digest_hex

let hit_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Rate_limit.Store.hit_pg"
    ~module_path:"packages/camavel_http/rate_limit.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 (t3 string int32 string) (t2 string string))
      ->! Caqti_type.(t2 int32 string))
      @@ "INSERT INTO rate_limit_windows (bucket_key, hits, reset_at) VALUES \
          (?, ?, ?::text::timestamptz) ON CONFLICT (bucket_key) DO UPDATE SET \
          hits = CASE WHEN rate_limit_windows.reset_at <= ?::text::timestamptz \
          THEN EXCLUDED.hits WHEN rate_limit_windows.hits >= 2147483647 - \
          EXCLUDED.hits THEN 2147483647 ELSE rate_limit_windows.hits + \
          EXCLUDED.hits END, reset_at = CASE WHEN rate_limit_windows.reset_at \
          <= ?::text::timestamptz THEN EXCLUDED.reset_at ELSE \
          rate_limit_windows.reset_at END RETURNING hits, to_char(reset_at AT \
          TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')")

let hit_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Rate_limit.Store.hit_sqlite"
    ~module_path:"packages/camavel_http/rate_limit.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 (t3 string int32 string) (t2 string string))
      ->! Caqti_type.(t2 int32 string))
      @@ "INSERT INTO rate_limit_windows (bucket_key, hits, reset_at) VALUES \
          (?, ?, ?) ON CONFLICT (bucket_key) DO UPDATE SET hits = CASE WHEN \
          rate_limit_windows.reset_at <= ? THEN excluded.hits WHEN \
          rate_limit_windows.hits >= 2147483647 - excluded.hits THEN \
          2147483647 ELSE rate_limit_windows.hits + excluded.hits END, \
          reset_at = CASE WHEN rate_limit_windows.reset_at <= ? THEN \
          excluded.reset_at ELSE rate_limit_windows.reset_at END RETURNING \
          hits, reset_at")

let reset_req =
  Camavel_db.Query_registry.register ~dialects:`Both
    ~name:"Camavel_http.Rate_limit.Store.reset"
    ~module_path:"packages/camavel_http/rate_limit.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "DELETE FROM rate_limit_windows WHERE bucket_key = ?")

let prune_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_http.Rate_limit.prune_pg"
    ~module_path:"packages/camavel_http/rate_limit.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM rate_limit_windows WHERE reset_at <= \
          ?::text::timestamptz RETURNING bucket_key")

let prune_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_http.Rate_limit.prune_sqlite"
    ~module_path:"packages/camavel_http/rate_limit.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->* Caqti_type.string)
      @@ "DELETE FROM rate_limit_windows WHERE reset_at <= ? RETURNING \
          bucket_key")

let build_decision ~(rule : Rule.t) ~now_f ~hits ~reset_f =
  let allowed = hits <= rule.limit in
  let remaining = max 0 (rule.limit - hits) in
  let reset_epoch_s = Int64.of_float (Float.ceil reset_f) in
  let retry_after_s =
    if allowed then 0 else max 1 (int_of_float (Float.ceil (reset_f -. now_f)))
  in
  {
    limiter = rule.name;
    allowed;
    limit = rule.limit;
    remaining;
    reset_epoch_s;
    retry_after_s;
  }

module Store = struct
  type mem_bucket = {
    mutable hits : int;
    reset_at : float;
    mutable last_seq : int64;
  }

  type t = {
    check_fn : Rule.t -> actor_key:string -> decision;
    reset_fn : limiter:string -> actor_key:string -> unit;
  }

  let register_queries () = ()

  let sql ~clock ?hmac_subkey pool =
    let is_pg =
      Camavel_db.Dialect.equal
        (Camavel_db.Pool.dialect pool)
        Camavel_db.Dialect.Postgres
    in
    let check_fn (rule : Rule.t) ~actor_key =
      let bucket_key =
        derive_bucket_key ?hmac_subkey ~limiter:rule.name ~actor_key ()
      in
      let now_pt = ptime_of_clock clock in
      let now_f = Ptime.to_float_s now_pt in
      let now_s = rfc3339_of_ptime now_pt in
      let next_reset_pt = add_seconds now_pt rule.window_s in
      let next_reset_s = rfc3339_of_ptime next_reset_pt in
      let cost_i32 = Int32.of_int (min max_int32_int (max 1 rule.cost)) in
      let req = if is_pg then hit_pg_req else hit_sqlite_req in
      let hits_i32, reset_at_s =
        Camavel_db.Query.On_pool.find ~name:"rate_limit.hit" pool req
          ((bucket_key, cost_i32, next_reset_s), (now_s, now_s))
      in
      let hits = Int32.to_int hits_i32 in
      let reset_f =
        match parse_ptime reset_at_s with
        | Some pt -> Ptime.to_float_s pt
        | None -> Ptime.to_float_s next_reset_pt
      in
      build_decision ~rule ~now_f ~hits ~reset_f
    in
    let reset_fn ~limiter ~actor_key =
      let bucket_key = derive_bucket_key ?hmac_subkey ~limiter ~actor_key () in
      Camavel_db.Query.On_pool.exec ~name:"rate_limit.reset" pool reset_req
        bucket_key
    in
    { check_fn; reset_fn }

  let in_memory ~clock ?(max_buckets = 16_384) () =
    if max_buckets < 1 then
      invalid_arg
        "Camavel_http.Rate_limit.Store.in_memory: max_buckets must be >= 1";
    let mutex = Eio.Mutex.create () in
    let table : (string, mem_bucket) Hashtbl.t =
      Hashtbl.create (min 128 max_buckets)
    in
    let seq = ref 0L in
    let next_seq () =
      seq := Int64.succ !seq;
      !seq
    in
    let module Expiry = Set.Make (struct
      type t = float * string

      let compare = compare
    end) in
    let module Recency = Set.Make (struct
      type t = int64 * string

      let compare = compare
    end) in
    let expiry = ref Expiry.empty and recency = ref Recency.empty in
    let remove key =
      match Hashtbl.find_opt table key with
      | None -> ()
      | Some b ->
          expiry := Expiry.remove (b.reset_at, key) !expiry;
          recency := Recency.remove (b.last_seq, key) !recency;
          Hashtbl.remove table key
    in
    let evict_if_needed ~now_f =
      if Hashtbl.length table >= max_buckets then
        let deadline, key = Expiry.min_elt !expiry in
        if deadline <= now_f then remove key
        else remove (snd (Recency.min_elt !recency))
    in
    let check_fn (rule : Rule.t) ~actor_key =
      let bucket_key = derive_bucket_key ~limiter:rule.name ~actor_key () in
      let now_f = Eio.Time.now clock in
      let cost = min max_int32_int (max 1 rule.cost) in
      let hits, reset_f =
        Eio.Mutex.use_rw ~protect:true mutex (fun () ->
            match Hashtbl.find_opt table bucket_key with
            | Some b when b.reset_at > now_f ->
                let next_hits =
                  if b.hits >= max_int32_int - cost then max_int32_int
                  else b.hits + cost
                in
                b.hits <- next_hits;
                recency := Recency.remove (b.last_seq, bucket_key) !recency;
                b.last_seq <- next_seq ();
                recency := Recency.add (b.last_seq, bucket_key) !recency;
                (b.hits, b.reset_at)
            | _ ->
                let reset_at = now_f +. float_of_int rule.window_s in
                remove bucket_key;
                evict_if_needed ~now_f;
                let last_seq = next_seq () in
                Hashtbl.replace table bucket_key
                  { hits = cost; reset_at; last_seq };
                expiry := Expiry.add (reset_at, bucket_key) !expiry;
                recency := Recency.add (last_seq, bucket_key) !recency;
                (cost, reset_at))
      in
      build_decision ~rule ~now_f ~hits ~reset_f
    in
    let reset_fn ~limiter ~actor_key =
      let bucket_key = derive_bucket_key ~limiter ~actor_key () in
      Eio.Mutex.use_rw ~protect:true mutex (fun () -> remove bucket_key)
    in
    { check_fn; reset_fn }

  let check store rule ~actor_key = store.check_fn rule ~actor_key
  let reset store ~limiter ~actor_key = store.reset_fn ~limiter ~actor_key
end

module Driver = struct
  module type S = sig
    type driver

    val driver_name : string
    val to_store : driver -> Store.t
  end

  let[@warning "-16"] bucket_key ?hmac_subkey ~limiter ~actor_key =
    derive_bucket_key ?hmac_subkey ~limiter ~actor_key ()

  let make ~driver_name ~check ~reset : Store.t =
    if String.length (String.trim driver_name) = 0 then
      invalid_arg
        "Camavel_http.Rate_limit.Driver.make: driver_name cannot be empty";
    { Store.check_fn = check; reset_fn = reset }
end

let prune_expired ?now pool =
  let now_pt = match now with Some pt -> pt | None -> Ptime_clock.now () in
  let now_s = rfc3339_of_ptime now_pt in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres -> prune_pg_req
    | Camavel_db.Dialect.Sqlite -> prune_sqlite_req
  in
  List.length
    (Camavel_db.Query.On_pool.collect_list ~name:"rate_limit.prune" pool req
       now_s)

let attach_quota_headers (d : decision) (resp : Response.t) : Response.t =
  resp
  |> Response.with_header "X-RateLimit-Limit" (string_of_int d.limit)
  |> Response.with_header "X-RateLimit-Remaining" (string_of_int d.remaining)
  |> Response.with_header "X-RateLimit-Reset" (Int64.to_string d.reset_epoch_s)

let html_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let is_htmx_request req =
  match Request.header req "HX-Request" with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

let is_json_surface req =
  let path = Request.path req in
  let is_api_path =
    String.equal path "/api" || String.starts_with ~prefix:"/api/" path
  in
  let is_inertia =
    match Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match Request.header req "Accept" with
    | Some v ->
        let low = String.lowercase_ascii v in
        let needle = "application/json" in
        let hlen = String.length low in
        let nlen = String.length needle in
        let rec loop i =
          if i + nlen > hlen then false
          else if String.sub low i nlen = needle then true
          else loop (i + 1)
        in
        loop 0
    | None -> false
  in
  is_api_path || is_inertia || accepts_json

let default_429_response (req : Request.t) (d : decision) : Response.t =
  let retry_after = max 1 d.retry_after_s in
  let message =
    Printf.sprintf "Too many requests. Please try again in %d seconds."
      retry_after
  in
  let base_resp =
    if is_json_surface req then
      let body =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("error", `String "too_many_requests");
            ("message", `String message);
            ("limiter", `String d.limiter);
            ("limit", `Int d.limit);
            ("remaining", `Int 0);
            ("resetAt", `Intlit (Int64.to_string d.reset_epoch_s));
            ("retryAfterSeconds", `Int retry_after);
          ]
      in
      Response.json Status.too_many_requests body
    else if is_htmx_request req then
      let fragment =
        Printf.sprintf
          "<div class=\"cm-flash-error\" role=\"alert\" data-limiter=\"%s\" \
           data-retry-after=\"%d\"><p><strong>Too many requests.</strong> \
           %s</p></div>"
          (html_escape d.limiter) retry_after (html_escape message)
      in
      Response.html Status.too_many_requests fragment
    else
      let doc =
        Printf.sprintf
          "<!DOCTYPE html><html lang=\"en\"><head><meta \
           charset=\"utf-8\"><meta name=\"viewport\" \
           content=\"width=device-width,initial-scale=1\"><title>429 Too Many \
           Requests</title></head><body><main class=\"cm-error-page\"><div \
           class=\"cm-flash-error\" role=\"alert\"><h1>429 Too Many \
           Requests</h1><p>%s</p><p>Limiter: \
           <code>%s</code></p></div></main></body></html>"
          (html_escape message) (html_escape d.limiter)
      in
      Response.html Status.too_many_requests doc
  in
  base_resp
  |> attach_quota_headers { d with remaining = 0 }
  |> Response.with_header "Retry-After" (string_of_int retry_after)
  |> Response.with_header "Cache-Control" "no-store, private"
  |> Response.add_vary "Accept"
  |> Response.add_vary "X-Inertia"

let middleware_many ~store ?(on_throttled = default_429_response) rules next req
    =
  let rec eval strictest = function
    | [] -> (
        let resp = next req in
        match strictest with
        | None -> resp
        | Some d -> attach_quota_headers d resp)
    | (rule : Rule.t) :: rest -> (
        match rule.key_by req with
        | `Bypass -> eval strictest rest
        | `Key actor_key ->
            let d = Store.check store rule ~actor_key in
            if not d.allowed then on_throttled req d
            else
              let next_strictest =
                match strictest with
                | None -> Some d
                | Some prev ->
                    if d.remaining < prev.remaining then Some d else Some prev
              in
              eval next_strictest rest)
  in
  eval None rules

let middleware ~store ?on_throttled rule =
  middleware_many ~store ?on_throttled [ rule ]
