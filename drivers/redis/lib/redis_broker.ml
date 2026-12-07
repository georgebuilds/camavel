(* MIT License. Multi-instance Redis/Valkey pub/sub Realtime.Broker implementation. *)

type t = {
  client : Redis_client.t;
  subscriber : Redis_client.Subscriber.t;
  prefix : string;
  replay_buffer_size : int;
  replay_ttl_s : int;
  mu : Stdlib.Mutex.t;
  subs :
    (string, (int, Camavel_http.Realtime.event -> unit) Hashtbl.t) Hashtbl.t;
  next_id : int Atomic.t;
}

let driver_name = "redis"
let wire_channel prefix ch = prefix ^ ":rt:ch:" ^ ch
let replay_key prefix ch = prefix ^ ":rt:replay:" ^ ch

let create ~sw ~net ~clock ?tls_upgrader ?(replay_buffer_size = 64)
    ?(replay_ttl_s = 3600) client =
  if replay_buffer_size < 0 then
    invalid_arg "Redis_broker.create: replay_buffer_size must be >= 0";
  if replay_ttl_s < 1 then
    invalid_arg "Redis_broker.create: replay_ttl_s must be >= 1";
  let cfg = Redis_client.config client in
  let prefix = cfg.key_prefix in
  let mu = Stdlib.Mutex.create () in
  let subs :
      (string, (int, Camavel_http.Realtime.event -> unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 32
  in
  let wire_prefix = prefix ^ ":rt:ch:" in
  let wire_prefix_len = String.length wire_prefix in
  let on_message ~channel:wire_ch ~payload =
    if String.starts_with ~prefix:wire_prefix wire_ch then
      let logical_ch =
        String.sub wire_ch wire_prefix_len
          (String.length wire_ch - wire_prefix_len)
      in
      match Yojson.Safe.from_string payload with
      | exception Yojson.Json_error _ -> ()
      | json -> (
          match Camavel_http.Realtime.event_of_yojson json with
          | Error _ -> ()
          | Ok ev ->
              let callbacks =
                Stdlib.Mutex.protect mu (fun () ->
                    match Hashtbl.find_opt subs logical_ch with
                    | None -> []
                    | Some tbl ->
                        Hashtbl.fold (fun _ cb acc -> cb :: acc) tbl [])
              in
              List.iter
                (fun cb ->
                  try cb ev with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | _ -> ())
                callbacks)
  in
  match
    Redis_client.Subscriber.start ~sw ~net ~clock ?tls_upgrader ~config:cfg
      ~on_message ()
  with
  | Error _ as err -> err
  | Ok subscriber ->
      Ok
        {
          client;
          subscriber;
          prefix;
          replay_buffer_size;
          replay_ttl_s;
          mu;
          subs;
          next_id = Atomic.make 0;
        }

let close t = Redis_client.Subscriber.close t.subscriber

let to_broker t =
  let publish ~channel ~(event : Camavel_http.Realtime.event) =
    let payload =
      Camavel_http.Realtime.event_to_yojson event |> Yojson.Safe.to_string
    in
    if t.replay_buffer_size > 0 then (
      let rkey = replay_key t.prefix channel in
      ignore (Redis_client.command t.client [ "LPUSH"; rkey; payload ]);
      ignore
        (Redis_client.command t.client
           [ "LTRIM"; rkey; "0"; string_of_int (t.replay_buffer_size - 1) ]);
      ignore
        (Redis_client.command t.client
           [ "EXPIRE"; rkey; string_of_int t.replay_ttl_s ]));
    match
      Redis_client.publish t.client
        ~channel:(wire_channel t.prefix channel)
        ~payload
    with
    | Ok _ -> Ok ()
    | Error err -> Error (Redis_client.error_to_string err)
  in
  let remove_local ~channel ~sub_id =
    let became_empty =
      Stdlib.Mutex.protect t.mu (fun () ->
          match Hashtbl.find_opt t.subs channel with
          | None -> false
          | Some tbl ->
              Hashtbl.remove tbl sub_id;
              if Hashtbl.length tbl = 0 then (
                Hashtbl.remove t.subs channel;
                true)
              else false)
    in
    if became_empty then
      ignore
        (Redis_client.Subscriber.unsubscribe t.subscriber
           (wire_channel t.prefix channel))
  in
  let subscribe ~sw ~channel ~on_event =
    let sub_id = Atomic.fetch_and_add t.next_id 1 in
    let need_wire_sub =
      Stdlib.Mutex.protect t.mu (fun () ->
          match Hashtbl.find_opt t.subs channel with
          | Some tbl ->
              Hashtbl.replace tbl sub_id on_event;
              false
          | None ->
              let tbl = Hashtbl.create 4 in
              Hashtbl.replace tbl sub_id on_event;
              Hashtbl.replace t.subs channel tbl;
              true)
    in
    let wire_res =
      if need_wire_sub then
        Redis_client.Subscriber.subscribe t.subscriber
          (wire_channel t.prefix channel)
      else Ok ()
    in
    match wire_res with
    | Error err ->
        remove_local ~channel ~sub_id;
        Error (Redis_client.error_to_string err)
    | Ok () ->
        let removed = Atomic.make false in
        let cancel () =
          if Atomic.compare_and_set removed false true then
            remove_local ~channel ~sub_id
        in
        Eio.Switch.on_release sw cancel;
        Ok (Camavel_http.Realtime.Broker.Driver.create_subscription cancel)
  in
  let unsubscribe sub =
    Camavel_http.Realtime.Broker.Driver.run_unsubscribe sub
  in
  let replay_since ~channel ~last_event_id ~limit =
    if
      t.replay_buffer_size <= 0 || String.length last_event_id = 0 || limit <= 0
    then Ok []
    else
      let rkey = replay_key t.prefix channel in
      match
        Redis_client.command t.client
          [ "LRANGE"; rkey; "0"; string_of_int (t.replay_buffer_size - 1) ]
      with
      | Error err -> Error (Redis_client.error_to_string err)
      | Ok (Resp3.Array items) ->
          (* LPUSH stores newest first; reverse to oldest-first *)
          let events =
            List.rev items
            |> List.filter_map (function
              | Resp3.Bulk_string raw | Resp3.Simple_string raw -> (
                  match Yojson.Safe.from_string raw with
                  | exception Yojson.Json_error _ -> None
                  | json -> (
                      match Camavel_http.Realtime.event_of_yojson json with
                      | Ok ev -> Some ev
                      | Error _ -> None))
              | _ -> None)
          in
          let rec after_id = function
            | [] -> []
            | (ev : Camavel_http.Realtime.event) :: rest ->
                if String.equal ev.id last_event_id then rest else after_id rest
          in
          let rec take n acc = function
            | [] -> List.rev acc
            | _ when n <= 0 -> List.rev acc
            | x :: xs -> take (n - 1) (x :: acc) xs
          in
          Ok (take limit [] (after_id events))
      | Ok Resp3.Null -> Ok []
      | Ok _ -> Error "Redis_broker.replay_since: unexpected LRANGE reply"
  in
  Camavel_http.Realtime.Broker.Driver.make ~driver_name ~publish ~subscribe
    ~unsubscribe ~replay_since ()
