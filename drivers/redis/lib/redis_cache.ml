(* MIT License. Multi-instance Redis/Valkey cache driver. *)

type t = {
  client : Redis_client.t;
  prefix : string;
  flight : string Camavel.Cache.Single_flight.group;
}

let driver_name = "redis"
let locality = Camavel.Cache.Shared_multi_instance

let increment_lua_script =
  "local key = KEYS[1]\n\
   local delta = ARGV[1]\n\
   local ttl_ms = tonumber(ARGV[2])\n\
   local existed = redis.call('EXISTS', key)\n\
   redis.call('INCRBY', key, delta)\n\
   if existed == 0 and ttl_ms > 0 then\n\
   redis.call('PEXPIRE', key, ttl_ms)\n\
   end\n\
   return redis.call('GET', key)"

let create ?prefix client =
  let base_prefix =
    match prefix with
    | Some p when String.length (String.trim p) > 0 -> String.trim p
    | _ -> (Redis_client.config client).key_prefix
  in
  {
    client;
    prefix = base_prefix ^ ":cache";
    flight = Camavel.Cache.Single_flight.create ();
  }

let full_key t key = Camavel.Cache.validate_key ~prefix:t.prefix key

let ms_of_ttl ttl_s =
  let ms = Int64.of_float (Float.ceil (ttl_s *. 1000.0)) in
  if ms < 1L then 1L else ms

let to_cache t =
  let get ~key =
    let k = full_key t key in
    match Redis_client.get t.client k with
    | Ok opt -> opt
    | Error err -> failwith (Redis_client.error_to_string err)
  in
  let put ~key ~ttl_s value =
    let k = full_key t key in
    if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then
      match Redis_client.unlink t.client [ k ] with
      | Ok _ -> ()
      | Error err -> failwith (Redis_client.error_to_string err)
    else
      match Redis_client.set t.client ~px_ms:(ms_of_ttl ttl_s) k value with
      | Ok _ -> ()
      | Error err -> failwith (Redis_client.error_to_string err)
  in
  let remember ~key ~ttl_s compute =
    let k = full_key t key in
    match get ~key with
    | Some v -> v
    | None ->
        Camavel.Cache.Single_flight.run t.flight ~key:k (fun () ->
            match get ~key with
            | Some v -> v
            | None ->
                let v = compute () in
                put ~key ~ttl_s v;
                v)
  in
  let forget ~key =
    let k = full_key t key in
    match Redis_client.unlink t.client [ k ] with
    | Ok _ -> ()
    | Error err -> failwith (Redis_client.error_to_string err)
  in
  let flush () =
    let prefix = t.prefix ^ ":" in
    let pattern = Buffer.create (String.length prefix + 1) in
    String.iter
      (fun c ->
        (match c with
        | '*' | '?' | '[' | ']' | '\\' -> Buffer.add_char pattern '\\'
        | _ -> ());
        Buffer.add_char pattern c)
      prefix;
    let pattern = Buffer.contents pattern ^ "*" in
    let rec scan cursor =
      match
        Redis_client.command t.client
          [ "SCAN"; cursor; "MATCH"; pattern; "COUNT"; "256" ]
      with
      | Error err -> failwith (Redis_client.error_to_string err)
      | Ok
          (Resp3.Array
             [
               (Resp3.Bulk_string next_cursor | Resp3.Simple_string next_cursor);
               Resp3.Array keys;
             ]) ->
          let key_strs =
            List.filter_map
              (function
                | (Resp3.Bulk_string s | Resp3.Simple_string s)
                  when String.starts_with ~prefix s ->
                    Some s
                | _ -> None)
              keys
          in
          (if key_strs <> [] then
             match Redis_client.unlink t.client key_strs with
             | Ok _ -> ()
             | Error err -> failwith (Redis_client.error_to_string err));
          if not (String.equal next_cursor "0") then scan next_cursor
      | Ok _ -> failwith "Redis_cache.flush: unexpected SCAN reply"
    in
    scan "0"
  in
  let[@warning "-16"] increment ~key ?(by = 1L) ~ttl_s =
    let k = full_key t key in
    if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then (
      forget ~key;
      by)
    else
      match
        Redis_client.evalsha_or_eval t.client ~script:increment_lua_script
          ~keys:[ k ]
          ~args:[ Int64.to_string by; Int64.to_string (ms_of_ttl ttl_s) ]
      with
      | Ok (Resp3.Integer n) -> n
      | Ok (Resp3.Bulk_string s | Resp3.Simple_string s) -> (
          match Int64.of_string_opt s with
          | Some n -> n
          | None -> failwith "Redis_cache.increment: non-integer reply")
      | Ok _ -> failwith "Redis_cache.increment: unexpected reply"
      | Error err -> failwith (Redis_client.error_to_string err)
  in
  Camavel.Cache.Driver.make ~driver_name ~locality ~get ~put ~remember ~forget
    ~flush ~increment
