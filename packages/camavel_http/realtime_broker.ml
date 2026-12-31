(* MIT License. Realtime pub/sub broker abstraction and in-memory single-node broker. *)

type subscription = { cancel : unit -> unit }

type t = {
  driver_name : string;
  publish :
    channel:string -> event:Realtime_channel.event -> (unit, string) result;
  subscribe :
    sw:Eio.Switch.t ->
    channel:string ->
    on_event:(Realtime_channel.event -> unit) ->
    (subscription, string) result;
  unsubscribe : subscription -> unit;
  replay_since :
    channel:string ->
    last_event_id:string ->
    limit:int ->
    (Realtime_channel.event list, string) result;
}

module Driver = struct
  module type S = sig
    type driver

    val driver_name : string
    val to_broker : driver -> t
  end

  let create_subscription cancel = { cancel }
  let run_unsubscribe sub = sub.cancel ()

  let make ~driver_name ~publish ~subscribe ~unsubscribe
      ?(replay_since = fun ~channel:_ ~last_event_id:_ ~limit:_ -> Ok []) () =
    let trimmed = String.trim driver_name in
    if String.length trimmed = 0 then
      invalid_arg
        "Camavel_http.Realtime.Broker.Driver.make: driver_name cannot be empty";
    { driver_name = trimmed; publish; subscribe; unsubscribe; replay_since }
end

type channel_state = {
  subscribers : (int, Realtime_channel.event -> unit) Hashtbl.t;
  replay : Realtime_channel.event Queue.t;
  mutable idle_since : int option;
}

module Int_map = Map.Make (Int)

let max_idle_channels = 1_024

let in_memory ?(replay_buffer_size = 64) () =
  if replay_buffer_size < 0 then
    invalid_arg
      "Camavel_http.Realtime.Broker.in_memory: replay_buffer_size must be >= 0";
  let mu = Stdlib.Mutex.create () in
  let channels : (string, channel_state) Hashtbl.t = Hashtbl.create 32 in
  let next_sub_id = Atomic.make 0 in
  (* Channels without subscribers, ordered by their last use. *)
  let idle = ref Int_map.empty in
  let idle_count = ref 0 in
  let use_seq = ref 0 in
  let leave_idle st =
    match st.idle_since with
    | None -> ()
    | Some seq ->
        idle := Int_map.remove seq !idle;
        decr idle_count;
        st.idle_since <- None
  in
  (* Records a use of [ch]. Call it with [mu] held after every change. *)
  let settle ch st =
    leave_idle st;
    if Hashtbl.length st.subscribers = 0 then
      if Queue.is_empty st.replay then Hashtbl.remove channels ch
      else (
        incr use_seq;
        st.idle_since <- Some !use_seq;
        idle := Int_map.add !use_seq ch !idle;
        incr idle_count;
        if !idle_count > max_idle_channels then (
          let seq, oldest = Int_map.min_binding !idle in
          idle := Int_map.remove seq !idle;
          decr idle_count;
          Hashtbl.remove channels oldest))
  in
  let get_or_create_channel ch =
    match Hashtbl.find_opt channels ch with
    | Some st -> st
    | None ->
        let st =
          {
            subscribers = Hashtbl.create 8;
            replay = Queue.create ();
            idle_since = None;
          }
        in
        Hashtbl.replace channels ch st;
        st
  in
  let publish ~channel ~event =
    let callbacks =
      Stdlib.Mutex.protect mu (fun () ->
          let st = get_or_create_channel channel in
          if replay_buffer_size > 0 then (
            Queue.add event st.replay;
            while Queue.length st.replay > replay_buffer_size do
              ignore (Queue.take st.replay)
            done);
          settle channel st;
          Hashtbl.fold (fun _ cb acc -> cb :: acc) st.subscribers [])
    in
    List.iter
      (fun cb ->
        try cb event with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())
      callbacks;
    Ok ()
  in
  let remove_sub ~channel ~sub_id =
    Stdlib.Mutex.protect mu (fun () ->
        match Hashtbl.find_opt channels channel with
        | None -> ()
        | Some st ->
            Hashtbl.remove st.subscribers sub_id;
            settle channel st)
  in
  let subscribe ~sw ~channel ~on_event =
    let sub_id = Atomic.fetch_and_add next_sub_id 1 in
    let removed = Atomic.make false in
    let cancel () =
      if Atomic.compare_and_set removed false true then
        remove_sub ~channel ~sub_id
    in
    Stdlib.Mutex.protect mu (fun () ->
        let st = get_or_create_channel channel in
        Hashtbl.replace st.subscribers sub_id on_event;
        settle channel st);
    Eio.Switch.on_release sw cancel;
    Ok { cancel }
  in
  let unsubscribe sub = sub.cancel () in
  let replay_since ~channel ~last_event_id ~limit =
    if String.length last_event_id = 0 || limit <= 0 then Ok []
    else
      let items =
        Stdlib.Mutex.protect mu (fun () ->
            match Hashtbl.find_opt channels channel with
            | None -> []
            | Some st ->
                settle channel st;
                Queue.fold (fun acc ev -> ev :: acc) [] st.replay |> List.rev)
      in
      let rec after_id = function
        | [] -> []
        | (ev : Realtime_channel.event) :: rest ->
            if String.equal ev.id last_event_id then rest else after_id rest
      in
      let rec take n acc = function
        | [] -> List.rev acc
        | _ when n <= 0 -> List.rev acc
        | x :: xs -> take (n - 1) (x :: acc) xs
      in
      Ok (take limit [] (after_id items))
  in
  { driver_name = "in_memory"; publish; subscribe; unsubscribe; replay_since }
