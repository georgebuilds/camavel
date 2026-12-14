(* MIT License. Atomic Lua EVALSHA sliding-window rate limiter for Redis/Valkey. *)

type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  hmac_subkey : string option;
  prefix : string;
  client : Redis_client.t;
  instance_id : string;
  seq : int Atomic.t;
}

let driver_name = "redis"

let sliding_window_lua_script =
  "-- KEYS[1] = \"<prefix>:rl:<Rate_limit.Driver.bucket_key>\"\n\
   -- ARGV[1] = now_ms, ARGV[2] = window_ms, ARGV[3] = limit, ARGV[4] = cost, \
   ARGV[5] = req_nonce\n\
   local key = KEYS[1]\n\
   local now_ms = tonumber(ARGV[1])\n\
   local window_ms = tonumber(ARGV[2])\n\
   local limit = tonumber(ARGV[3])\n\
   local cost = tonumber(ARGV[4])\n\
   local nonce = ARGV[5]\n\
   local cutoff = now_ms - window_ms\n\n\
   redis.call(\"ZREMRANGEBYSCORE\", key, \"-inf\", cutoff)\n\
   local current = tonumber(redis.call(\"ZCARD\", key))\n\
   if current + cost <= limit then\n\
   for i = 1, cost do\n\
   redis.call(\"ZADD\", key, now_ms, nonce .. \":\" .. tostring(i))\n\
   end\n\
   redis.call(\"PEXPIRE\", key, window_ms)\n\
   local remaining = limit - (current + cost)\n\
   local reset_ms = now_ms + window_ms\n\
   return { 1, remaining, math.floor((reset_ms + 999) / 1000), 0 }\n\
   else\n\
   local oldest = redis.call(\"ZRANGE\", key, 0, 0, \"WITHSCORES\")\n\
   local oldest_ms = now_ms\n\
   if oldest[2] ~= nil then oldest_ms = tonumber(oldest[2]) end\n\
   local retry_ms = math.max(1000, (oldest_ms + window_ms) - now_ms)\n\
   local retry_s = math.floor((retry_ms + 999) / 1000)\n\
   local reset_s = math.floor((oldest_ms + window_ms + 999) / 1000)\n\
   return { 0, 0, reset_s, retry_s }\n\
   end"

let create ~clock ?hmac_subkey ?prefix client =
  let base_prefix =
    match prefix with
    | Some p when String.length (String.trim p) > 0 -> String.trim p
    | _ -> (Redis_client.config client).key_prefix
  in
  let instance_id = Camavel.Uuid_v7.generate_string ~clock () in
  {
    clock;
    hmac_subkey;
    prefix = base_prefix;
    client;
    instance_id;
    seq = Atomic.make 0;
  }

let redis_key t ~limiter ~actor_key =
  let bucket =
    Camavel_http.Rate_limit.Driver.bucket_key ?hmac_subkey:t.hmac_subkey
      ~limiter ~actor_key
  in
  t.prefix ^ ":rl:" ^ bucket

let int64_of_resp = function
  | Resp3.Integer n -> Some n
  | Resp3.Bulk_string s | Resp3.Simple_string s -> Int64.of_string_opt s
  | _ -> None

let to_store t =
  let check (rule : Camavel_http.Rate_limit.Rule.t) ~actor_key :
      Camavel_http.Rate_limit.decision =
    let key = redis_key t ~limiter:rule.name ~actor_key in
    let now_s = Eio.Time.now t.clock in
    let now_ms = Int64.of_float (Float.floor (now_s *. 1000.0)) in
    let window_ms = Int64.mul (Int64.of_int rule.window_s) 1000L in
    let cost = max 1 rule.cost in
    let seq = Atomic.fetch_and_add t.seq 1 in
    let nonce = Printf.sprintf "%s-%Ld-%d" t.instance_id now_ms seq in
    match
      Redis_client.evalsha_or_eval t.client ~script:sliding_window_lua_script
        ~keys:[ key ]
        ~args:
          [
            Int64.to_string now_ms;
            Int64.to_string window_ms;
            string_of_int rule.limit;
            string_of_int cost;
            nonce;
          ]
    with
    | Error err -> failwith (Redis_client.error_to_string err)
    | Ok (Resp3.Array [ a; rem; reset; retry ]) -> (
        match
          ( int64_of_resp a,
            int64_of_resp rem,
            int64_of_resp reset,
            int64_of_resp retry )
        with
        | Some a_n, Some rem_n, Some reset_epoch_s, Some retry_n ->
            let allowed = a_n = 1L in
            {
              Camavel_http.Rate_limit.limiter = rule.name;
              allowed;
              limit = rule.limit;
              remaining = max 0 (Int64.to_int rem_n);
              reset_epoch_s;
              retry_after_s =
                (if allowed then 0 else max 1 (Int64.to_int retry_n));
            }
        | _ -> failwith "Redis_rate_limit: malformed Lua numeric reply")
    | Ok _ -> failwith "Redis_rate_limit: unexpected Lua reply shape"
  in
  let reset ~limiter ~actor_key =
    let key = redis_key t ~limiter ~actor_key in
    match Redis_client.unlink t.client [ key ] with
    | Ok _ -> ()
    | Error err -> failwith (Redis_client.error_to_string err)
  in
  Camavel_http.Rate_limit.Driver.make ~driver_name ~check ~reset
