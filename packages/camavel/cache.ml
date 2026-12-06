type t = {
  driver_name : string;
  get : key:string -> string option;
  put : key:string -> ttl_s:float -> string -> unit;
  remember : key:string -> ttl_s:float -> (unit -> string) -> string;
  forget : key:string -> unit;
  flush : unit -> unit;
  increment : key:string -> ?by:int64 -> ttl_s:float -> int64;
}

type entry = { value : string; expires_at : float; mutable last_seq : int64 }

let in_memory ~clock ?(max_entries = 4096) () =
  let max_entries = max 1 max_entries in
  let mutex = Eio.Mutex.create () in
  let table : (string, entry) Hashtbl.t = Hashtbl.create (min 64 max_entries) in
  let seq = ref 0L in
  let next_seq () =
    seq := Int64.succ !seq;
    !seq
  in
  let evict_if_needed ~now =
    if Hashtbl.length table > max_entries then (
      let expired = ref [] in
      Hashtbl.iter
        (fun k e -> if now >= e.expires_at then expired := k :: !expired)
        table;
      List.iter (Hashtbl.remove table) !expired;
      while Hashtbl.length table > max_entries do
        let oldest = ref None in
        Hashtbl.iter
          (fun k e ->
            match !oldest with
            | None -> oldest := Some (k, e.last_seq)
            | Some (_, s) when Int64.compare e.last_seq s < 0 ->
                oldest := Some (k, e.last_seq)
            | _ -> ())
          table;
        match !oldest with Some (k, _) -> Hashtbl.remove table k | None -> ()
      done)
  in
  let get_locked ~now key =
    match Hashtbl.find_opt table key with
    | None -> None
    | Some e when now >= e.expires_at ->
        Hashtbl.remove table key;
        None
    | Some e ->
        e.last_seq <- next_seq ();
        Some e.value
  in
  let put_locked ~now ~ttl_s key value =
    if ttl_s <= 0.0 then Hashtbl.remove table key
    else (
      Hashtbl.replace table key
        { value; expires_at = now +. ttl_s; last_seq = next_seq () };
      evict_if_needed ~now)
  in
  let get ~key =
    let now = Eio.Time.now clock in
    Eio.Mutex.use_rw ~protect:true mutex (fun () -> get_locked ~now key)
  in
  let put ~key ~ttl_s value =
    let now = Eio.Time.now clock in
    Eio.Mutex.use_rw ~protect:true mutex (fun () ->
        put_locked ~now ~ttl_s key value)
  in
  let remember ~key ~ttl_s compute =
    match get ~key with
    | Some v -> v
    | None ->
        let v = compute () in
        put ~key ~ttl_s v;
        v
  in
  let forget ~key =
    Eio.Mutex.use_rw ~protect:true mutex (fun () -> Hashtbl.remove table key)
  in
  let flush () =
    Eio.Mutex.use_rw ~protect:true mutex (fun () -> Hashtbl.clear table)
  in
  let[@warning "-16"] increment ~key ?(by = 1L) ~ttl_s =
    let now = Eio.Time.now clock in
    Eio.Mutex.use_rw ~protect:true mutex (fun () ->
        match Hashtbl.find_opt table key with
        | Some e when now < e.expires_at ->
            let cur = Option.value ~default:0L (Int64.of_string_opt e.value) in
            let next_val = Int64.add cur by in
            Hashtbl.replace table key
              {
                value = Int64.to_string next_val;
                expires_at = e.expires_at;
                last_seq = next_seq ();
              };
            next_val
        | _ ->
            Hashtbl.remove table key;
            let next_val = by in
            if ttl_s > 0.0 then (
              Hashtbl.replace table key
                {
                  value = Int64.to_string next_val;
                  expires_at = now +. ttl_s;
                  last_seq = next_seq ();
                };
              evict_if_needed ~now);
            next_val)
  in
  { driver_name = "in_memory"; get; put; remember; forget; flush; increment }
