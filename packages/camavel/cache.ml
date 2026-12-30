type locality = Process_local | Shared_multi_instance

type t = {
  driver_name : string;
  get : key:string -> string option;
  put : key:string -> ttl_s:float -> string -> unit;
  remember : key:string -> ttl_s:float -> (unit -> string) -> string;
  forget : key:string -> unit;
  flush : unit -> unit;
  increment : key:string -> ?by:int64 -> ttl_s:float -> int64;
}

module Locality_ephemeron = Ephemeron.K1.Make (struct
  type nonrec t = t

  let equal = ( == )
  let hash c = Hashtbl.hash c.driver_name
end)

let locality_mu = Stdlib.Mutex.create ()

let locality_table : locality Locality_ephemeron.t =
  Locality_ephemeron.create 16

let register_locality cache loc =
  Stdlib.Mutex.protect locality_mu (fun () ->
      Locality_ephemeron.replace locality_table cache loc)

let locality cache =
  match
    Stdlib.Mutex.protect locality_mu (fun () ->
        Locality_ephemeron.find_opt locality_table cache)
  with
  | Some loc -> loc
  | None -> (
      match cache.driver_name with
      | "sql_shared" | "tiered_sql_shared" -> Shared_multi_instance
      | _ -> Process_local)

module Driver = struct
  module type S = sig
    type driver

    val driver_name : string
    val locality : locality
    val to_cache : driver -> t
  end

  let make ~driver_name ~locality ~get ~put ~remember ~forget ~flush ~increment
      =
    let trimmed = String.trim driver_name in
    if String.length trimmed = 0 then
      invalid_arg "Camavel.Cache.Driver.make: driver_name cannot be empty";
    let cache =
      { driver_name = trimmed; get; put; remember; forget; flush; increment }
    in
    register_locality cache locality;
    cache
end

let has_control_byte s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let code = Char.code s.[i] in
      if code <= 0x1F || code = 0x7F then true else loop (i + 1)
  in
  loop 0

let validate_key ?prefix key =
  if String.length key = 0 then invalid_arg "Camavel.Cache: key cannot be empty";
  if has_control_byte key then
    invalid_arg "Camavel.Cache: key cannot contain NUL or control bytes";
  let combined =
    match prefix with
    | None | Some "" -> key
    | Some p ->
        if has_control_byte p then
          invalid_arg
            "Camavel.Cache: key prefix cannot contain NUL or control bytes";
        p ^ ":" ^ key
  in
  let total_len = String.length combined in
  if total_len < 1 || total_len > 512 then
    invalid_arg
      (Printf.sprintf "Camavel.Cache: key length %d exceeds allowed [1..512]"
         total_len);
  combined

module Single_flight = struct
  type 'a outcome =
    | Ok_val of 'a
    | Failed of exn * Printexc.raw_backtrace
    | Leader_cancelled

  type 'a flight = {
    promise : 'a outcome Eio.Promise.t;
    resolver : 'a outcome Eio.Promise.u;
    mutable resolved : bool;
  }

  type 'a group = {
    mutex : Eio.Mutex.t;
    flights : (string, 'a flight) Hashtbl.t;
  }

  let create () = { mutex = Eio.Mutex.create (); flights = Hashtbl.create 32 }

  let run group ~key compute =
    let rec attempt () =
      let role =
        Eio.Mutex.use_rw ~protect:true group.mutex (fun () ->
            match Hashtbl.find_opt group.flights key with
            | Some existing -> `Follower existing
            | None ->
                let promise, resolver = Eio.Promise.create () in
                let fl = { promise; resolver; resolved = false } in
                Hashtbl.replace group.flights key fl;
                `Leader fl)
      in
      match role with
      | `Follower fl -> (
          match Eio.Promise.await fl.promise with
          | Ok_val v -> v
          | Failed (exn, bt) -> Printexc.raise_with_backtrace exn bt
          | Leader_cancelled -> attempt ())
      | `Leader fl -> (
          let finish outcome =
            Eio.Cancel.protect (fun () ->
                Eio.Mutex.use_rw ~protect:true group.mutex (fun () ->
                    (match Hashtbl.find_opt group.flights key with
                    | Some cur when cur == fl ->
                        Hashtbl.remove group.flights key
                    | _ -> ());
                    if not fl.resolved then (
                      fl.resolved <- true;
                      Eio.Promise.resolve fl.resolver outcome)))
          in
          match compute () with
          | v ->
              finish (Ok_val v);
              v
          | exception (Eio.Cancel.Cancelled _ as exn) ->
              finish Leader_cancelled;
              raise exn
          | exception exn ->
              let bt = Printexc.get_raw_backtrace () in
              finish (Failed (exn, bt));
              Printexc.raise_with_backtrace exn bt)
    in
    attempt ()
end

module Memory = struct
  type stats = {
    entries : int;
    max_entries : int;
    hits : int64;
    misses : int64;
    evictions : int64;
  }

  type entry = { value : string; expires_at : float; mutable last_seq : int64 }

  type handle = {
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    prefix : string option;
    max_entries : int;
    mutex : Eio.Mutex.t;
    table : (string, entry) Hashtbl.t;
    flight : string Single_flight.group;
    mutable seq : int64;
    mutable hits : int64;
    mutable misses : int64;
    mutable evictions : int64;
  }

  let next_seq h =
    h.seq <- Int64.succ h.seq;
    h.seq

  let evict_if_needed h ~now =
    if Hashtbl.length h.table > h.max_entries then (
      let expired = ref [] in
      Hashtbl.iter
        (fun k e -> if now >= e.expires_at then expired := k :: !expired)
        h.table;
      List.iter (Hashtbl.remove h.table) !expired;
      while Hashtbl.length h.table > h.max_entries do
        let oldest = ref None in
        Hashtbl.iter
          (fun k e ->
            match !oldest with
            | None -> oldest := Some (k, e.last_seq)
            | Some (_, s) when Int64.compare e.last_seq s < 0 ->
                oldest := Some (k, e.last_seq)
            | _ -> ())
          h.table;
        match !oldest with
        | Some (k, _) ->
            Hashtbl.remove h.table k;
            h.evictions <- Int64.succ h.evictions
        | None -> ()
      done)

  let get_locked h ~now full_key =
    match Hashtbl.find_opt h.table full_key with
    | None ->
        h.misses <- Int64.succ h.misses;
        None
    | Some e when now >= e.expires_at ->
        Hashtbl.remove h.table full_key;
        h.misses <- Int64.succ h.misses;
        None
    | Some e ->
        e.last_seq <- next_seq h;
        h.hits <- Int64.succ h.hits;
        Some e.value

  let put_locked h ~now ~ttl_s full_key value =
    if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then
      Hashtbl.remove h.table full_key
    else (
      Hashtbl.replace h.table full_key
        { value; expires_at = now +. ttl_s; last_seq = next_seq h };
      evict_if_needed h ~now)

  let create ~clock ?prefix ?(max_entries = 4096) () =
    if max_entries < 1 then
      invalid_arg "Camavel.Cache.Memory.create: max_entries must be >= 1";
    (match prefix with
    | Some p when has_control_byte p ->
        invalid_arg
          "Camavel.Cache.Memory.create: prefix cannot contain control bytes"
    | _ -> ());
    {
      clock;
      prefix;
      max_entries;
      mutex = Eio.Mutex.create ();
      table = Hashtbl.create (min 64 max_entries);
      flight = Single_flight.create ();
      seq = 0L;
      hits = 0L;
      misses = 0L;
      evictions = 0L;
    }

  let stats h =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        {
          entries = Hashtbl.length h.table;
          max_entries = h.max_entries;
          hits = h.hits;
          misses = h.misses;
          evictions = h.evictions;
        })

  let prune_expired h =
    let now = Eio.Time.now h.clock in
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        let expired = ref [] in
        Hashtbl.iter
          (fun k e -> if now >= e.expires_at then expired := k :: !expired)
          h.table;
        List.iter (Hashtbl.remove h.table) !expired;
        List.length !expired)

  let service h =
    let get_full full_key =
      let now = Eio.Time.now h.clock in
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
          get_locked h ~now full_key)
    in
    let put_full full_key ~ttl_s value =
      let now = Eio.Time.now h.clock in
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
          put_locked h ~now ~ttl_s full_key value)
    in
    let get ~key =
      let full_key = validate_key ?prefix:h.prefix key in
      get_full full_key
    in
    let put ~key ~ttl_s value =
      let full_key = validate_key ?prefix:h.prefix key in
      put_full full_key ~ttl_s value
    in
    let remember ~key ~ttl_s compute =
      let full_key = validate_key ?prefix:h.prefix key in
      match get_full full_key with
      | Some v -> v
      | None ->
          Single_flight.run h.flight ~key:full_key (fun () ->
              match get_full full_key with
              | Some v -> v
              | None ->
                  let v = compute () in
                  put_full full_key ~ttl_s v;
                  v)
    in
    let forget ~key =
      let full_key = validate_key ?prefix:h.prefix key in
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
          Hashtbl.remove h.table full_key)
    in
    let flush () =
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () -> Hashtbl.clear h.table)
    in
    let[@warning "-16"] increment ~key ?(by = 1L) ~ttl_s =
      let full_key = validate_key ?prefix:h.prefix key in
      let now = Eio.Time.now h.clock in
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
          match Hashtbl.find_opt h.table full_key with
          | _ when (not (Float.is_finite ttl_s)) || ttl_s <= 0. ->
              Hashtbl.remove h.table full_key;
              by
          | Some e when now < e.expires_at ->
              let cur =
                Option.value ~default:0L (Int64.of_string_opt e.value)
              in
              let next_val = Int64.add cur by in
              Hashtbl.replace h.table full_key
                {
                  value = Int64.to_string next_val;
                  expires_at = e.expires_at;
                  last_seq = next_seq h;
                };
              next_val
          | _ ->
              Hashtbl.remove h.table full_key;
              let next_val = by in
              if Float.is_finite ttl_s && ttl_s > 0.0 then (
                Hashtbl.replace h.table full_key
                  {
                    value = Int64.to_string next_val;
                    expires_at = now +. ttl_s;
                    last_seq = next_seq h;
                  };
                evict_if_needed h ~now);
              next_val)
    in
    { driver_name = "in_memory"; get; put; remember; forget; flush; increment }
end

let in_memory ~clock ?max_entries () =
  Memory.service (Memory.create ~clock ?max_entries ())

module Sql = struct
  let rfc3339_of_ptime pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

  let ptime_of_clock clock =
    let now_f = Eio.Time.now clock in
    match Ptime.of_float_s now_f with Some pt -> pt | None -> Ptime.epoch

  let add_seconds pt secs =
    match Ptime.Span.of_float_s secs with
    | None -> pt
    | Some sp -> Option.value ~default:pt (Ptime.add_span pt sp)

  let escape_like s =
    let buf = Buffer.create (String.length s) in
    String.iter
      (fun c ->
        (match c with '\\' | '%' | '_' -> Buffer.add_char buf '\\' | _ -> ());
        Buffer.add_char buf c)
      s;
    Buffer.contents buf

  let is_contract_envelope raw =
    if String.length raw >= 15 && raw.[0] = '{' then
      match Yojson.Safe.from_string raw with
      | `Assoc fields -> (
          match
            ( List.assoc_opt "k" fields,
              List.assoc_opt "c" fields,
              List.assoc_opt "v" fields )
          with
          | Some (`String "contract"), Some (`String _), Some _ -> true
          | _ -> false)
      | _ -> false
      | exception Yojson.Json_error _ -> false
    else false

  let encode_sql_value value =
    if is_contract_envelope value then value
    else
      Yojson.Safe.to_string
        (`Assoc [ ("k", `String "raw"); ("v", `String value) ])

  let decode_sql_value raw_json =
    match Yojson.Safe.from_string raw_json with
    | `Assoc fields -> (
        match (List.assoc_opt "k" fields, List.assoc_opt "v" fields) with
        | Some (`String "raw"), Some (`String v) -> v
        | Some (`String "int64"), Some (`Int n) ->
            Int64.to_string (Int64.of_int n)
        | Some (`String "int64"), Some (`Intlit s) -> s
        | Some (`String "int64"), Some (`String s) -> s
        | _ -> raw_json)
    | _ -> raw_json
    | exception Yojson.Json_error _ -> raw_json

  let get_pg_req =
    Camavel_db.Query_registry.register ~dialects:`Postgres_only
      ~name:"Camavel.Cache.Sql.get_pg" ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->? Caqti_type.string)
        @@ "SELECT value_json::text FROM cache_entries WHERE cache_key = ? AND \
            expires_at > ?::text::timestamptz")

  let get_sqlite_req =
    Camavel_db.Query_registry.register ~dialects:`Sqlite_only
      ~name:"Camavel.Cache.Sql.get_sqlite"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->? Caqti_type.string)
        @@ "SELECT value_json FROM cache_entries WHERE cache_key = ? AND \
            expires_at > ?")

  let put_pg_req =
    Camavel_db.Query_registry.register ~dialects:`Postgres_only
      ~name:"Camavel.Cache.Sql.put_pg" ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
        @@ "INSERT INTO cache_entries (cache_key, value_json, expires_at, \
            updated_at) VALUES (?, ?::text::jsonb, ?::text::timestamptz, \
            ?::text::timestamptz) ON CONFLICT (cache_key) DO UPDATE SET \
            value_json = EXCLUDED.value_json, expires_at = \
            EXCLUDED.expires_at, updated_at = EXCLUDED.updated_at")

  let put_sqlite_req =
    Camavel_db.Query_registry.register ~dialects:`Sqlite_only
      ~name:"Camavel.Cache.Sql.put_sqlite"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
        @@ "INSERT INTO cache_entries (cache_key, value_json, expires_at, \
            updated_at) VALUES (?, ?, ?, ?) ON CONFLICT (cache_key) DO UPDATE \
            SET value_json = excluded.value_json, expires_at = \
            excluded.expires_at, updated_at = excluded.updated_at")

  let forget_req =
    Camavel_db.Query_registry.register ~dialects:`Both
      ~name:"Camavel.Cache.Sql.forget" ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.string ->. Caqti_type.unit)
        @@ "DELETE FROM cache_entries WHERE cache_key = ?")

  let flush_all_req =
    Camavel_db.Query_registry.register ~dialects:`Both
      ~name:"Camavel.Cache.Sql.flush_all"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.unit ->. Caqti_type.unit) @@ "DELETE FROM cache_entries")

  let flush_sqlite_req =
    Camavel_db.Query_registry.register ~dialects:`Sqlite_only
      ~name:"Camavel.Cache.Sql.flush_sqlite"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.string ->. Caqti_type.unit)
        @@ "DELETE FROM cache_entries WHERE instr(cache_key, ?) = 1")

  let flush_prefix_req =
    Camavel_db.Query_registry.register ~dialects:`Postgres_only
      ~name:"Camavel.Cache.Sql.flush_prefix"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.string ->. Caqti_type.unit)
        @@ "DELETE FROM cache_entries WHERE cache_key LIKE ? ESCAPE '\\'")

  let increment_param_type =
    Caqti_type.(
      t2
        (t4 string int64 string string)
        (t2 (t4 string int64 int64 int64) string))

  let increment_pg_req =
    Camavel_db.Query_registry.register ~dialects:`Postgres_only
      ~name:"Camavel.Cache.Sql.increment_pg"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (increment_param_type ->! Caqti_type.int64)
        @@ "INSERT INTO cache_entries (cache_key, value_json, expires_at, \
            updated_at) VALUES (?, jsonb_build_object('k', 'int64', 'v', \
            ?::bigint), ?::text::timestamptz, ?::text::timestamptz) ON \
            CONFLICT (cache_key) DO UPDATE SET value_json = \
            jsonb_build_object('k', 'int64', 'v', CASE WHEN \
            cache_entries.expires_at <= ?::text::timestamptz THEN ?::bigint \
            WHEN cache_entries.value_json->>'k' = 'int64' THEN \
            (cache_entries.value_json->>'v')::bigint + ?::bigint ELSE \
            ?::bigint END), expires_at = CASE WHEN cache_entries.expires_at <= \
            ?::text::timestamptz THEN EXCLUDED.expires_at ELSE \
            cache_entries.expires_at END, updated_at = EXCLUDED.updated_at \
            RETURNING (value_json->>'v')::bigint")

  let increment_sqlite_req =
    Camavel_db.Query_registry.register ~dialects:`Sqlite_only
      ~name:"Camavel.Cache.Sql.increment_sqlite"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (increment_param_type ->! Caqti_type.int64)
        @@ "INSERT INTO cache_entries (cache_key, value_json, expires_at, \
            updated_at) VALUES (?, json_object('k', 'int64', 'v', ?), ?, ?) ON \
            CONFLICT (cache_key) DO UPDATE SET value_json = json_object('k', \
            'int64', 'v', CASE WHEN cache_entries.expires_at <= ? THEN ? WHEN \
            json_extract(cache_entries.value_json, '$.k') = 'int64' THEN \
            CAST(json_extract(cache_entries.value_json, '$.v') AS INTEGER) + ? \
            ELSE ? END), expires_at = CASE WHEN cache_entries.expires_at <= ? \
            THEN excluded.expires_at ELSE cache_entries.expires_at END, \
            updated_at = excluded.updated_at RETURNING \
            CAST(json_extract(value_json, '$.v') AS INTEGER)")

  let prune_pg_req =
    Camavel_db.Query_registry.register ~dialects:`Postgres_only
      ~name:"Camavel.Cache.Sql.prune_pg"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.string ->* Caqti_type.string)
        @@ "DELETE FROM cache_entries WHERE expires_at <= ?::text::timestamptz \
            RETURNING cache_key")

  let prune_sqlite_req =
    Camavel_db.Query_registry.register ~dialects:`Sqlite_only
      ~name:"Camavel.Cache.Sql.prune_sqlite"
      ~module_path:"packages/camavel/cache.ml"
      Caqti_request.Infix.(
        (Caqti_type.string ->* Caqti_type.string)
        @@ "DELETE FROM cache_entries WHERE expires_at <= ? RETURNING cache_key")

  let register_queries () = ()

  let prune_expired ?now pool =
    let now_pt = match now with Some pt -> pt | None -> Ptime_clock.now () in
    let now_s = rfc3339_of_ptime now_pt in
    let req =
      match Camavel_db.Pool.dialect pool with
      | Camavel_db.Dialect.Postgres -> prune_pg_req
      | Camavel_db.Dialect.Sqlite -> prune_sqlite_req
    in
    List.length
      (Camavel_db.Query.On_pool.collect_list ~name:"cache.sql.prune" pool req
         now_s)

  let make ~clock ?prefix pool =
    (match prefix with
    | Some p when has_control_byte p ->
        invalid_arg
          "Camavel.Cache.Sql.make: prefix cannot contain control bytes"
    | _ -> ());
    let flight = Single_flight.create () in
    let is_pg =
      Camavel_db.Dialect.equal
        (Camavel_db.Pool.dialect pool)
        Camavel_db.Dialect.Postgres
    in
    let get_full full_key =
      let now_s = rfc3339_of_ptime (ptime_of_clock clock) in
      let req = if is_pg then get_pg_req else get_sqlite_req in
      match
        Camavel_db.Query.On_pool.find_opt ~name:"cache.sql.get" pool req
          (full_key, now_s)
      with
      | None -> None
      | Some raw_json -> Some (decode_sql_value raw_json)
    in
    let put_full full_key ~ttl_s value =
      if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then
        Camavel_db.Query.On_pool.exec ~name:"cache.sql.forget" pool forget_req
          full_key
      else
        let now_pt = ptime_of_clock clock in
        let exp_pt = add_seconds now_pt ttl_s in
        let now_s = rfc3339_of_ptime now_pt in
        let exp_s = rfc3339_of_ptime exp_pt in
        let encoded = encode_sql_value value in
        let req = if is_pg then put_pg_req else put_sqlite_req in
        Camavel_db.Query.On_pool.exec ~name:"cache.sql.put" pool req
          (full_key, encoded, exp_s, now_s)
    in
    let get ~key = get_full (validate_key ?prefix key) in
    let put ~key ~ttl_s value =
      put_full (validate_key ?prefix key) ~ttl_s value
    in
    let remember ~key ~ttl_s compute =
      let full_key = validate_key ?prefix key in
      match get_full full_key with
      | Some v -> v
      | None ->
          Single_flight.run flight ~key:full_key (fun () ->
              match get_full full_key with
              | Some v -> v
              | None ->
                  let v = compute () in
                  put_full full_key ~ttl_s v;
                  v)
    in
    let forget ~key =
      let full_key = validate_key ?prefix key in
      Camavel_db.Query.On_pool.exec ~name:"cache.sql.forget" pool forget_req
        full_key
    in
    let flush () =
      match prefix with
      | Some p when String.length p > 0 ->
          if not is_pg then
            Camavel_db.Query.On_pool.exec ~name:"cache.sql.flush_sqlite" pool
              flush_sqlite_req (p ^ ":")
          else
            let pat = escape_like p ^ ":%" in
            Camavel_db.Query.On_pool.exec ~name:"cache.sql.flush_prefix" pool
              flush_prefix_req pat
      | _ ->
          Camavel_db.Query.On_pool.exec ~name:"cache.sql.flush_all" pool
            flush_all_req ()
    in
    let[@warning "-16"] increment ~key ?(by = 1L) ~ttl_s =
      let full_key = validate_key ?prefix key in
      if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then (
        Camavel_db.Query.On_pool.exec ~name:"cache.sql.forget" pool forget_req
          full_key;
        by)
      else
        let now_pt = ptime_of_clock clock in
        let exp_pt = add_seconds now_pt ttl_s in
        let now_s = rfc3339_of_ptime now_pt in
        let exp_s = rfc3339_of_ptime exp_pt in
        let req = if is_pg then increment_pg_req else increment_sqlite_req in
        Camavel_db.Query.On_pool.find ~name:"cache.sql.increment" pool req
          ((full_key, by, exp_s, now_s), ((now_s, by, by, by), now_s))
    in
    { driver_name = "sql_shared"; get; put; remember; forget; flush; increment }
end

module Tiered = struct
  let make ~l1 ~l2 ~l1_max_ttl_s =
    if (not (Float.is_finite l1_max_ttl_s)) || l1_max_ttl_s <= 0.0 then
      invalid_arg
        "Camavel.Cache.Tiered.make: l1_max_ttl_s must be finite and > 0.0";
    let flight = Single_flight.create () in
    (* Keep promotion state bounded while reads wait on the shared cache. *)
    let stripes =
      Array.init 64 (fun _ -> (Eio.Mutex.create (), Atomic.make 0))
    in
    let stripe key = stripes.(Hashtbl.hash key mod Array.length stripes) in
    let promote key ttl_s read =
      let mu, generation = stripe key in
      let before = Atomic.get generation in
      let result = read () in
      Option.iter
        (fun value ->
          Eio.Mutex.use_rw ~protect:true mu (fun () ->
              if
                Atomic.get generation = before
                && Float.is_finite ttl_s && ttl_s > 0.
              then l1.put ~key ~ttl_s value))
        result;
      result
    in
    let clamp_l1 ttl_s = Float.min ttl_s l1_max_ttl_s in
    let get ~key =
      match l1.get ~key with
      | Some _ as hit -> hit
      | None -> promote key l1_max_ttl_s (fun () -> l2.get ~key)
    in
    let put ~key ~ttl_s value =
      l2.put ~key ~ttl_s value;
      if (not (Float.is_finite ttl_s)) || ttl_s <= 0.0 then l1.forget ~key
      else l1.put ~key ~ttl_s:(clamp_l1 ttl_s) value
    in
    let remember ~key ~ttl_s compute =
      match l1.get ~key with
      | Some v -> v
      | None ->
          Single_flight.run flight ~key (fun () ->
              match l1.get ~key with
              | Some v -> v
              | None -> (
                  match
                    promote key (clamp_l1 ttl_s) (fun () -> l2.get ~key)
                  with
                  | Some v -> v
                  | None ->
                      let v = compute () in
                      l2.put ~key ~ttl_s v;
                      if Float.is_finite ttl_s && ttl_s > 0.0 then
                        l1.put ~key ~ttl_s:(clamp_l1 ttl_s) v;
                      v))
    in
    let forget ~key =
      l2.forget ~key;
      l1.forget ~key
    in
    let flush () =
      l2.flush ();
      l1.flush ()
    in
    let[@warning "-16"] increment ~key ?by ~ttl_s =
      let mu, generation = stripe key in
      Fun.protect
        ~finally:(fun () ->
          Eio.Cancel.protect (fun () ->
              Eio.Mutex.use_rw ~protect:true mu (fun () ->
                  Atomic.incr generation;
                  l1.forget ~key)))
        (fun () -> l2.increment ~key ?by ~ttl_s)
    in
    Driver.make
      ~driver_name:("tiered_" ^ l2.driver_name)
      ~locality:(locality l2) ~get ~put ~remember ~forget ~flush ~increment
end

module Typed = struct
  type decode_failure =
    [ `Invalid_envelope of string
    | `Contract_mismatch of Camavel_http.Contract_yojson.decode_error list ]

  let rec schema_tag : type a. a Camavel_shared.Contract.t -> string = function
    | Camavel_shared.Contract.String -> "string"
    | Bool -> "bool"
    | Int32_count -> "int32_count"
    | Int64_bigint -> "int64_bigint"
    | Iso_date -> "iso_date"
    | Rfc3339_utc -> "rfc3339_utc"
    | Id { brand; _ } -> "id:" ^ brand
    | Option inner -> "option:" ^ schema_tag inner
    | Patch inner -> "patch:" ^ schema_tag inner
    | List inner -> "list:" ^ schema_tag inner
    | Object { name; _ } -> name
    | Variant { name; _ } -> name
    | Custom { name; _ } -> name
    | Named { name; _ } -> name

  let encode_envelope contract value =
    let payload = Camavel_http.Contract_yojson.encode contract value in
    Yojson.Safe.to_string
      (`Assoc
         [
           ("k", `String "contract");
           ("c", `String (schema_tag contract));
           ("v", payload);
         ])

  let decode_envelope contract raw =
    match Yojson.Safe.from_string raw with
    | exception Yojson.Json_error msg ->
        Error (`Invalid_envelope ("Invalid JSON payload: " ^ msg))
    | `Assoc fields -> (
        let expected = schema_tag contract in
        match
          ( List.assoc_opt "k" fields,
            List.assoc_opt "c" fields,
            List.assoc_opt "v" fields )
        with
        | Some (`String "contract"), Some (`String actual), Some payload -> (
            if not (String.equal actual expected) then
              Error
                (`Invalid_envelope
                   (Printf.sprintf
                      "Contract schema mismatch: expected %S, got %S" expected
                      actual))
            else
              match Camavel_http.Contract_yojson.decode contract payload with
              | Ok v -> Ok v
              | Error errs -> Error (`Contract_mismatch errs))
        | _ ->
            Error
              (`Invalid_envelope
                 "Missing or invalid contract cache envelope fields (k, c, v)"))
    | _ ->
        Error
          (`Invalid_envelope "Expected JSON object for contract cache envelope")

  let get_strict cache ~key contract =
    match cache.get ~key with
    | None -> Ok None
    | Some raw -> (
        match decode_envelope contract raw with
        | Ok v -> Ok (Some v)
        | Error _ as err -> err)

  let get cache ~key contract =
    match get_strict cache ~key contract with
    | Ok opt -> opt
    | Error _ ->
        cache.forget ~key;
        None

  let put cache ~key ~ttl_s contract value =
    cache.put ~key ~ttl_s (encode_envelope contract value)

  let remember cache ~key ~ttl_s contract compute =
    let recompute_via_flight () =
      let raw =
        cache.remember ~key ~ttl_s (fun () ->
            encode_envelope contract (compute ()))
      in
      match decode_envelope contract raw with
      | Ok v -> v
      | Error _ ->
          cache.forget ~key;
          let v = compute () in
          put cache ~key ~ttl_s contract v;
          v
    in
    match get_strict cache ~key contract with
    | Ok (Some v) -> v
    | Ok None -> recompute_via_flight ()
    | Error _ ->
        cache.forget ~key;
        recompute_via_flight ()

  let forget cache ~key = cache.forget ~key

  let pp_decode_failure fmt = function
    | `Invalid_envelope msg ->
        Format.fprintf fmt "Invalid cache envelope: %s" msg
    | `Contract_mismatch errs ->
        let rendered =
          List.map
            (fun (e : Camavel_http.Contract_yojson.decode_error) ->
              let p =
                match e.path with
                | [] -> "$"
                | segs -> "$." ^ String.concat "." segs
              in
              Printf.sprintf "%s: %s" p e.message)
            errs
          |> String.concat "; "
        in
        Format.fprintf fmt "Contract decode mismatch: %s" rendered
end
