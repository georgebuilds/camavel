(* MIT License. In-process Eio RESP3 mock server supporting pooled commands,
   Lua EVALSHA/NOSCRIPT fallback, sorted-set sliding windows, SCAN/UNLINK, and
   RESP3 Push-frame pub/sub fanout. *)

open Camavel_driver_redis

type entry =
  | Str of string
  | Set_val of (string, unit) Hashtbl.t
  | List_val of string list
  | Zset_val of (string * float) list

type stored = { mutable value : entry; mutable expires_at_ms : int64 option }

type sub_conn = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  close_fn : unit -> unit;
  write_mu : Eio.Mutex.t;
  channels : (string, unit) Hashtbl.t;
}

type t = {
  port : int;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  password : string option;
  mu : Stdlib.Mutex.t;
  dbs : (int, (string, stored) Hashtbl.t) Hashtbl.t;
  scripts : (string, string) Hashtbl.t;
  subs : (int, sub_conn) Hashtbl.t;
  clients : (int, unit -> unit) Hashtbl.t;
  ignore_ping : bool;
  next_sub_id : int Atomic.t;
  stop_u : unit Eio.Promise.u;
  stop_once : bool Atomic.t;
}

let now_ms t = Int64.of_float (Float.floor (Eio.Time.now t.clock *. 1000.0))

let get_db t db_idx =
  match Hashtbl.find_opt t.dbs db_idx with
  | Some tbl -> tbl
  | None ->
      let tbl = Hashtbl.create 64 in
      Hashtbl.replace t.dbs db_idx tbl;
      tbl

let is_expired ~now_ms (s : stored) =
  match s.expires_at_ms with Some exp -> now_ms >= exp | None -> false

let get_live_entry t ~db_idx key =
  let tbl = get_db t db_idx in
  let now = now_ms t in
  match Hashtbl.find_opt tbl key with
  | None -> None
  | Some st when is_expired ~now_ms:now st ->
      Hashtbl.remove tbl key;
      None
  | Some st -> Some st

let glob_match ~pattern text =
  let plen = String.length pattern in
  let tlen = String.length text in
  let rec loop pi ti =
    if pi = plen then ti = tlen
    else if pattern.[pi] = '*' then
      loop (pi + 1) ti || (ti < tlen && loop pi (ti + 1))
    else if ti < tlen && (pattern.[pi] = '?' || pattern.[pi] = text.[ti]) then
      loop (pi + 1) (ti + 1)
    else false
  in
  loop 0 0

let eval_lua_script t ~db_idx ~script ~keys ~args =
  let tbl = get_db t db_idx in
  let now = now_ms t in
  if String.contains script 'Z' && String.contains script 'C' then
    (* Sliding-window sorted-set rate-limit Lua script *)
    match (keys, args) with
    | [ key ], [ now_s; win_s; lim_s; cost_s; nonce ] ->
        let req_now_ms = Int64.of_string now_s in
        let window_ms = Int64.of_string win_s in
        let limit = int_of_string lim_s in
        let cost = int_of_string cost_s in
        let cutoff = Int64.sub req_now_ms window_ms in
        let cutoff_f = Int64.to_float cutoff in
        let now_f = Int64.to_float req_now_ms in
        let existing =
          match get_live_entry t ~db_idx key with
          | Some { value = Zset_val items; _ } -> items
          | _ -> []
        in
        let kept = List.filter (fun (_m, score) -> score > cutoff_f) existing in
        let current = List.length kept in
        if current + cost <= limit then (
          let added =
            List.init cost (fun i ->
                (Printf.sprintf "%s:%d" nonce (i + 1), now_f))
          in
          let updated = kept @ added in
          Hashtbl.replace tbl key
            {
              value = Zset_val updated;
              expires_at_ms = Some (Int64.add now window_ms);
            };
          let remaining = limit - (current + cost) in
          let reset_ms = Int64.add req_now_ms window_ms in
          let reset_s = Int64.div (Int64.add reset_ms 999L) 1000L in
          Resp3.Array
            [
              Resp3.Integer 1L;
              Resp3.Integer (Int64.of_int remaining);
              Resp3.Integer reset_s;
              Resp3.Integer 0L;
            ])
        else (
          Hashtbl.replace tbl key
            {
              value = Zset_val kept;
              expires_at_ms = Some (Int64.add now window_ms);
            };
          let oldest_ms =
            match kept with
            | [] -> req_now_ms
            | (_, s0) :: rest ->
                let min_s =
                  List.fold_left (fun acc (_, s) -> Float.min acc s) s0 rest
                in
                Int64.of_float min_s
          in
          let until_ms = Int64.sub (Int64.add oldest_ms window_ms) req_now_ms in
          let retry_ms = if until_ms < 1000L then 1000L else until_ms in
          let retry_s = Int64.div (Int64.add retry_ms 999L) 1000L in
          let reset_s =
            Int64.div (Int64.add (Int64.add oldest_ms window_ms) 999L) 1000L
          in
          Resp3.Array
            [
              Resp3.Integer 0L;
              Resp3.Integer 0L;
              Resp3.Integer reset_s;
              Resp3.Integer retry_s;
            ])
    | _ ->
        Resp3.Simple_error
          { code = "ERR"; message = "invalid sliding window args" }
  else
    (* Cache atomic INCRBY + PEXPIRE Lua script *)
    match (keys, args) with
    | [ key ], [ delta_s; ttl_ms_s ] ->
        let delta = Int64.of_string delta_s in
        let ttl_ms = Int64.of_string ttl_ms_s in
        let next_val, exp_opt =
          match get_live_entry t ~db_idx key with
          | Some ({ value = Str cur_s; expires_at_ms } as _st) ->
              let cur = Option.value ~default:0L (Int64.of_string_opt cur_s) in
              (Int64.add cur delta, expires_at_ms)
          | _ ->
              let exp =
                if ttl_ms > 0L then Some (Int64.add now ttl_ms) else None
              in
              (delta, exp)
        in
        Hashtbl.replace tbl key
          { value = Str (Int64.to_string next_val); expires_at_ms = exp_opt };
        Resp3.Integer next_val
    | _ ->
        Resp3.Simple_error
          { code = "ERR"; message = "unsupported Lua script in mock server" }

let extract_cmd = function
  | Resp3.Array items ->
      Some
        (List.filter_map
           (function
             | Resp3.Bulk_string s | Resp3.Simple_string s -> Some s | _ -> None)
           items)
  | _ -> None

let handle_client t sock =
  let reader = Eio.Buf_read.of_flow ~max_size:(4 * 1024 * 1024) sock in
  let write_mu = Eio.Mutex.create () in
  let send_val v =
    let wire = Resp3.encode_value v in
    Eio.Mutex.use_rw ~protect:true write_mu (fun () ->
        Eio.Flow.copy_string wire sock)
  in
  let sub_id = Atomic.fetch_and_add t.next_sub_id 1 in
  let sub_channels : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  let registered_sub = ref false in
  let register_sub () =
    if not !registered_sub then (
      registered_sub := true;
      Stdlib.Mutex.protect t.mu (fun () ->
          Hashtbl.replace t.subs sub_id
            {
              flow = (sock :> Eio.Flow.two_way_ty Eio.Resource.t);
              close_fn =
                (fun () ->
                  (try Eio.Flow.shutdown sock `All with _ -> ());
                  try Eio.Flow.close sock with _ -> ());
              write_mu;
              channels = sub_channels;
            }))
  in
  let unregister_sub () =
    if !registered_sub then
      Stdlib.Mutex.protect t.mu (fun () -> Hashtbl.remove t.subs sub_id)
  in
  let authed = ref (Option.is_none t.password) in
  let db_idx = ref 0 in
  Fun.protect ~finally:unregister_sub (fun () ->
      let rec loop () =
        match Resp3.read_value reader with
        | Error _ -> ()
        | Ok raw_val -> (
            match extract_cmd raw_val with
            | None ->
                send_val
                  (Resp3.Simple_error
                     { code = "ERR"; message = "expected array command" });
                loop ()
            | Some [] -> loop ()
            | Some (cmd_raw :: args) ->
                let cmd = String.uppercase_ascii cmd_raw in
                if cmd = "HELLO" then (
                  let auth_ok =
                    match (t.password, args) with
                    | None, _ -> true
                    | Some expected, _ :: "AUTH" :: _user :: pass :: _ ->
                        Eqaf.equal expected pass
                    | Some _, _ -> false
                  in
                  if auth_ok then (
                    authed := true;
                    send_val
                      (Resp3.Map
                         [
                           ( Resp3.Bulk_string "server",
                             Resp3.Bulk_string "valkey-mock" );
                           (Resp3.Bulk_string "proto", Resp3.Integer 3L);
                         ]))
                  else
                    send_val
                      (Resp3.Simple_error
                         { code = "WRONGPASS"; message = "invalid credentials" });
                  loop ())
                else if not !authed then (
                  send_val
                    (Resp3.Simple_error
                       { code = "NOAUTH"; message = "Authentication required" });
                  loop ())
                else (
                  (match (cmd, args) with
                  | "PING", [] when t.ignore_ping -> ()
                  | "PING", [] -> send_val (Resp3.Simple_string "PONG")
                  | "PING", [ msg ] -> send_val (Resp3.Bulk_string msg)
                  | "SLEEP", [ ms_s ] -> (
                      match int_of_string_opt ms_s with
                      | Some ms when ms >= 0 ->
                          Eio.Time.sleep t.clock (float_of_int ms /. 1000.0);
                          send_val (Resp3.Simple_string "OK")
                      | _ ->
                          send_val
                            (Resp3.Simple_error
                               { code = "ERR"; message = "invalid SLEEP ms" }))
                  | "SELECT", [ idx_s ] -> (
                      match int_of_string_opt idx_s with
                      | Some i when i >= 0 && i <= 15 ->
                          db_idx := i;
                          send_val (Resp3.Simple_string "OK")
                      | _ ->
                          send_val
                            (Resp3.Simple_error
                               { code = "ERR"; message = "invalid DB index" }))
                  | "GET", [ key ] ->
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match get_live_entry t ~db_idx:!db_idx key with
                            | Some { value = Str s; _ } -> Resp3.Bulk_string s
                            | _ -> Resp3.Null)
                      in
                      send_val reply
                  | "SET", key :: value :: opts ->
                      let rec parse_opts px nx xx = function
                        | [] -> (px, nx, xx)
                        | "PX" :: ms :: rest ->
                            parse_opts (Int64.of_string_opt ms) nx xx rest
                        | "EX" :: s :: rest ->
                            parse_opts
                              (Option.map
                                 (fun v -> Int64.mul v 1000L)
                                 (Int64.of_string_opt s))
                              nx xx rest
                        | "NX" :: rest -> parse_opts px true xx rest
                        | "XX" :: rest -> parse_opts px nx true rest
                        | _ :: rest -> parse_opts px nx xx rest
                      in
                      let px, nx, xx = parse_opts None false false opts in
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            let exists =
                              Option.is_some
                                (get_live_entry t ~db_idx:!db_idx key)
                            in
                            if (nx && exists) || (xx && not exists) then
                              Resp3.Null
                            else
                              let exp =
                                Option.map
                                  (fun ms -> Int64.add (now_ms t) ms)
                                  px
                              in
                              let tbl = get_db t !db_idx in
                              Hashtbl.replace tbl key
                                { value = Str value; expires_at_ms = exp };
                              Resp3.Simple_string "OK")
                      in
                      send_val reply
                  | ("DEL" | "UNLINK"), keys ->
                      let count =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            let tbl = get_db t !db_idx in
                            List.fold_left
                              (fun acc k ->
                                if Hashtbl.mem tbl k then (
                                  Hashtbl.remove tbl k;
                                  Int64.succ acc)
                                else acc)
                              0L keys)
                      in
                      send_val (Resp3.Integer count)
                  | "PEXPIRE", [ key; ms_s ] ->
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match
                              ( get_live_entry t ~db_idx:!db_idx key,
                                Int64.of_string_opt ms_s )
                            with
                            | Some st, Some ms ->
                                st.expires_at_ms <-
                                  Some (Int64.add (now_ms t) ms);
                                Resp3.Integer 1L
                            | _ -> Resp3.Integer 0L)
                      in
                      send_val reply
                  | "EXPIRE", [ key; s_s ] ->
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match
                              ( get_live_entry t ~db_idx:!db_idx key,
                                Int64.of_string_opt s_s )
                            with
                            | Some st, Some s ->
                                st.expires_at_ms <-
                                  Some
                                    (Int64.add (now_ms t) (Int64.mul s 1000L));
                                Resp3.Integer 1L
                            | _ -> Resp3.Integer 0L)
                      in
                      send_val reply
                  | "SADD", key :: members ->
                      let added =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            let tbl = get_db t !db_idx in
                            let set_tbl =
                              match get_live_entry t ~db_idx:!db_idx key with
                              | Some { value = Set_val s; _ } -> s
                              | _ ->
                                  let s = Hashtbl.create 8 in
                                  Hashtbl.replace tbl key
                                    { value = Set_val s; expires_at_ms = None };
                                  s
                            in
                            List.fold_left
                              (fun acc m ->
                                if Hashtbl.mem set_tbl m then acc
                                else (
                                  Hashtbl.replace set_tbl m ();
                                  Int64.succ acc))
                              0L members)
                      in
                      send_val (Resp3.Integer added)
                  | "SREM", key :: members ->
                      let removed =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match get_live_entry t ~db_idx:!db_idx key with
                            | Some { value = Set_val set_tbl; _ } ->
                                List.fold_left
                                  (fun acc m ->
                                    if Hashtbl.mem set_tbl m then (
                                      Hashtbl.remove set_tbl m;
                                      Int64.succ acc)
                                    else acc)
                                  0L members
                            | _ -> 0L)
                      in
                      send_val (Resp3.Integer removed)
                  | "SMEMBERS", [ key ] ->
                      let items =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match get_live_entry t ~db_idx:!db_idx key with
                            | Some { value = Set_val set_tbl; _ } ->
                                Hashtbl.fold
                                  (fun m () acc -> Resp3.Bulk_string m :: acc)
                                  set_tbl []
                            | _ -> [])
                      in
                      send_val (Resp3.Set items)
                  | "LPUSH", key :: vals ->
                      let len =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            let tbl = get_db t !db_idx in
                            let cur, exp =
                              match get_live_entry t ~db_idx:!db_idx key with
                              | Some { value = List_val l; expires_at_ms } ->
                                  (l, expires_at_ms)
                              | _ -> ([], None)
                            in
                            let next =
                              List.fold_left (fun acc v -> v :: acc) cur vals
                            in
                            Hashtbl.replace tbl key
                              { value = List_val next; expires_at_ms = exp };
                            Int64.of_int (List.length next))
                      in
                      send_val (Resp3.Integer len)
                  | "LTRIM", [ key; start_s; stop_s ] ->
                      Stdlib.Mutex.protect t.mu (fun () ->
                          match get_live_entry t ~db_idx:!db_idx key with
                          | Some ({ value = List_val l; _ } as st) ->
                              let start_i =
                                max 0
                                  (Option.value ~default:0
                                     (int_of_string_opt start_s))
                              in
                              let stop_i =
                                Option.value
                                  ~default:(List.length l - 1)
                                  (int_of_string_opt stop_s)
                              in
                              let trimmed =
                                l
                                |> List.mapi (fun i x -> (i, x))
                                |> List.filter_map (fun (i, x) ->
                                    if i >= start_i && i <= stop_i then Some x
                                    else None)
                              in
                              st.value <- List_val trimmed
                          | _ -> ());
                      send_val (Resp3.Simple_string "OK")
                  | "LRANGE", [ key; start_s; stop_s ] ->
                      let items =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match get_live_entry t ~db_idx:!db_idx key with
                            | Some { value = List_val l; _ } ->
                                let n = List.length l in
                                let start_i =
                                  max 0
                                    (Option.value ~default:0
                                       (int_of_string_opt start_s))
                                in
                                let raw_stop =
                                  Option.value ~default:(n - 1)
                                    (int_of_string_opt stop_s)
                                in
                                let stop_i =
                                  if raw_stop < 0 then n + raw_stop
                                  else raw_stop
                                in
                                l
                                |> List.mapi (fun i x -> (i, x))
                                |> List.filter_map (fun (i, x) ->
                                    if i >= start_i && i <= stop_i then
                                      Some (Resp3.Bulk_string x)
                                    else None)
                            | _ -> [])
                      in
                      send_val (Resp3.Array items)
                  | "SCAN", _cursor :: rest ->
                      let rec find_match = function
                        | "MATCH" :: pat :: _ -> Some pat
                        | _ :: xs -> find_match xs
                        | [] -> None
                      in
                      let pat = find_match rest in
                      let keys =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            let tbl = get_db t !db_idx in
                            let now = now_ms t in
                            Hashtbl.fold
                              (fun k st acc ->
                                if is_expired ~now_ms:now st then acc
                                else
                                  match pat with
                                  | None -> Resp3.Bulk_string k :: acc
                                  | Some p when glob_match ~pattern:p k ->
                                      Resp3.Bulk_string k :: acc
                                  | Some _ -> acc)
                              tbl [])
                      in
                      send_val
                        (Resp3.Array [ Resp3.Bulk_string "0"; Resp3.Array keys ])
                  | "EVALSHA", sha :: num_k_s :: rest ->
                      let num_k = int_of_string num_k_s in
                      let rec split n acc xs =
                        if n <= 0 then (List.rev acc, xs)
                        else
                          match xs with
                          | [] -> (List.rev acc, [])
                          | h :: tl -> split (n - 1) (h :: acc) tl
                      in
                      let keys, argv = split num_k [] rest in
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            match Hashtbl.find_opt t.scripts sha with
                            | None ->
                                Resp3.Simple_error
                                  {
                                    code = "NOSCRIPT";
                                    message =
                                      "No matching script. Please use EVAL.";
                                  }
                            | Some script ->
                                eval_lua_script t ~db_idx:!db_idx ~script ~keys
                                  ~args:argv)
                      in
                      send_val reply
                  | "EVAL", script :: num_k_s :: rest ->
                      let num_k = int_of_string num_k_s in
                      let rec split n acc xs =
                        if n <= 0 then (List.rev acc, xs)
                        else
                          match xs with
                          | [] -> (List.rev acc, [])
                          | h :: tl -> split (n - 1) (h :: acc) tl
                      in
                      let keys, argv = split num_k [] rest in
                      let sha =
                        Digestif.SHA1.(digest_string script |> to_hex)
                      in
                      let reply =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            Hashtbl.replace t.scripts sha script;
                            eval_lua_script t ~db_idx:!db_idx ~script ~keys
                              ~args:argv)
                      in
                      send_val reply
                  | "SUBSCRIBE", channels ->
                      register_sub ();
                      List.iter
                        (fun ch ->
                          let count =
                            Stdlib.Mutex.protect t.mu (fun () ->
                                Hashtbl.replace sub_channels ch ();
                                Hashtbl.length sub_channels)
                          in
                          send_val
                            (Resp3.Push
                               [
                                 Resp3.Bulk_string "subscribe";
                                 Resp3.Bulk_string ch;
                                 Resp3.Integer (Int64.of_int count);
                               ]))
                        channels
                  | "UNSUBSCRIBE", channels ->
                      List.iter
                        (fun ch ->
                          let count =
                            Stdlib.Mutex.protect t.mu (fun () ->
                                Hashtbl.remove sub_channels ch;
                                Hashtbl.length sub_channels)
                          in
                          send_val
                            (Resp3.Push
                               [
                                 Resp3.Bulk_string "unsubscribe";
                                 Resp3.Bulk_string ch;
                                 Resp3.Integer (Int64.of_int count);
                               ]))
                        channels
                  | "PUBLISH", [ channel; payload ] ->
                      let targets =
                        Stdlib.Mutex.protect t.mu (fun () ->
                            Hashtbl.fold
                              (fun _ sc acc ->
                                if Hashtbl.mem sc.channels channel then
                                  sc :: acc
                                else acc)
                              t.subs [])
                      in
                      let push_wire =
                        Resp3.encode_value
                          (Resp3.Push
                             [
                               Resp3.Bulk_string "message";
                               Resp3.Bulk_string channel;
                               Resp3.Bulk_string payload;
                             ])
                      in
                      let delivered = ref 0L in
                      List.iter
                        (fun sc ->
                          try
                            Eio.Mutex.use_rw ~protect:true sc.write_mu
                              (fun () -> Eio.Flow.copy_string push_wire sc.flow);
                            delivered := Int64.succ !delivered
                          with _ -> ())
                        targets;
                      send_val (Resp3.Integer !delivered)
                  | other, _ ->
                      send_val
                        (Resp3.Simple_error
                           {
                             code = "ERR";
                             message = "unknown mock command " ^ other;
                           }));
                  loop ()))
      in
      loop ())

let close t =
  if Atomic.compare_and_set t.stop_once false true then
    Eio.Promise.resolve t.stop_u ()

let start ~sw ~net ~clock ?password ?(ignore_ping = false) () =
  let listen_sock =
    Eio.Net.listen net ~sw ~backlog:64 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listen_sock with
    | `Tcp (_, p) -> p
    | _ -> failwith "Resp3_mock_server: expected TCP port"
  in
  let stop_p, stop_u = Eio.Promise.create () in
  let t =
    {
      port;
      clock;
      password;
      mu = Stdlib.Mutex.create ();
      dbs = Hashtbl.create 4;
      scripts = Hashtbl.create 16;
      subs = Hashtbl.create 16;
      clients = Hashtbl.create 16;
      ignore_ping;
      next_sub_id = Atomic.make 0;
      stop_u;
      stop_once = Atomic.make false;
    }
  in
  Eio.Switch.on_release sw (fun () -> close t);
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server ~max_connections:128 ~stop:stop_p
        ~on_error:(fun _ -> ())
        listen_sock
        (fun sock _addr ->
          let id = Atomic.fetch_and_add t.next_sub_id 1 in
          Hashtbl.replace t.clients id (fun () ->
              Eio.Flow.shutdown sock `All);
          Fun.protect
            ~finally:(fun () -> Hashtbl.remove t.clients id)
            (fun () -> handle_client t sock));
      `Stop_daemon);
  t

let port t = t.port

let uri ?(db = 0) ?password t =
  let auth = match password with None -> "" | Some p -> ":" ^ p ^ "@" in
  Uri.of_string (Printf.sprintf "redis://%s127.0.0.1:%d/%d" auth t.port db)

let all_keys t =
  Stdlib.Mutex.protect t.mu (fun () ->
      Hashtbl.fold
        (fun _ tbl acc -> Hashtbl.fold (fun k _ a -> k :: a) tbl acc)
        t.dbs [])

let all_string_values t =
  Stdlib.Mutex.protect t.mu (fun () ->
      Hashtbl.fold
        (fun _ tbl acc ->
          Hashtbl.fold
            (fun _ st a -> match st.value with Str s -> s :: a | _ -> a)
            tbl acc)
        t.dbs [])

let clear_scripts t =
  Stdlib.Mutex.protect t.mu (fun () -> Hashtbl.clear t.scripts)

let drop_clients t =
  Hashtbl.fold (fun _ drop acc -> drop :: acc) t.clients []
  |> List.iter (fun drop -> try drop () with _ -> ())

let drop_subscribers t =
  let conns =
    Stdlib.Mutex.protect t.mu (fun () ->
        Hashtbl.fold (fun _ sc acc -> sc :: acc) t.subs [])
  in
  List.iter (fun sc -> sc.close_fn ()) conns
