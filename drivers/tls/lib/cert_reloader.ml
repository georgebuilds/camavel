(* MIT License. Lock-free Atomic.t TLS config holder + POSIX SIGHUP reloader. *)

type reload_event = {
  generation : int;
  reloaded_at : Ptime.t;
  leaf_fingerprints : (string * string) list;
  min_not_after : Ptime.t;
}

type state = { generation : int; bundle : Tls_config.loaded_bundle }

type t = {
  config : Tls_config.config;
  now : unit -> Ptime.t;
  on_reload : (reload_event -> unit) option;
  on_reload_error : (Tls_config.error -> unit) option;
  active : state Atomic.t;
}

let create ?(now = Ptime_clock.now) ?on_reload ?on_reload_error config =
  match Tls_config.load_bundle ~now:(now ()) config with
  | Error _ as e -> e
  | Ok bundle ->
      Ok
        {
          config;
          now;
          on_reload;
          on_reload_error;
          active = Atomic.make { generation = 1; bundle };
        }

let current t = (Atomic.get t.active).bundle.tls_server

let supports_host t name =
  match Result.bind (Domain_name.of_string name) Domain_name.host with
  | Error _ -> false
  | Ok host ->
      let chains =
        match (Tls.Config.of_server (current t)).own_certificates with
        | `None -> []
        | `Single chain -> [ chain ]
        | `Multiple chains -> chains
        | `Multiple_default (chain, rest) -> chain :: rest
      in
      List.exists
        (function
          | leaf :: _, _ -> X509.Certificate.supports_hostname leaf host
          | _ -> false)
        chains

let generation t = (Atomic.get t.active).generation
let current_fingerprints t = (Atomic.get t.active).bundle.leaf_fingerprints

let reload t =
  let ts = t.now () in
  match Tls_config.load_bundle ~now:ts t.config with
  | Error err ->
      Option.iter
        (fun cb ->
          try cb err with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())
        t.on_reload_error;
      Error err
  | Ok bundle ->
      let rec swap_generation () =
        let prev = Atomic.get t.active in
        let next_gen = prev.generation + 1 in
        if
          Atomic.compare_and_set t.active prev { generation = next_gen; bundle }
        then next_gen
        else swap_generation ()
      in
      let next_gen = swap_generation () in
      let ev =
        {
          generation = next_gen;
          reloaded_at = ts;
          leaf_fingerprints = bundle.leaf_fingerprints;
          min_not_after = bundle.min_not_after;
        }
      in
      Option.iter
        (fun cb ->
          try cb ev with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())
        t.on_reload;
      Ok ev

let install_sighup ~sw ~clock t =
  let pending = Atomic.make false in
  let closed = Atomic.make false in
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock pipe_r;
  Unix.set_nonblock pipe_w;
  let on_sighup _signum =
    Atomic.set pending true;
    if not (Atomic.get closed) then
      try ignore (Unix.single_write_substring pipe_w "r" 0 1) with _ -> ()
  in
  let prev_sighup = Sys.signal Sys.sighup (Sys.Signal_handle on_sighup) in
  Eio.Switch.on_release sw (fun () ->
      Atomic.set closed true;
      Sys.set_signal Sys.sighup prev_sighup;
      (try Unix.close pipe_r with Unix.Unix_error _ -> ());
      try Unix.close pipe_w with Unix.Unix_error _ -> ());
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let drain_pipe () =
        let buf = Bytes.create 32 in
        let rec loop () =
          match Unix.read pipe_r buf 0 32 with
          | n when n > 0 -> loop ()
          | _ -> ()
          | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _)
            ->
              ()
          | exception _ -> ()
        in
        loop ()
      in
      let rec loop () =
        if Atomic.get closed then `Stop_daemon
        else if Atomic.exchange pending false then (
          drain_pipe ();
          ignore (reload t);
          loop ())
        else
          match
            Eio.Time.with_timeout clock 0.05 (fun () ->
                Eio_unix.await_readable pipe_r;
                Ok ())
          with
          | Ok () ->
              drain_pipe ();
              ignore (Atomic.exchange pending false);
              if not (Atomic.get closed) then ignore (reload t);
              loop ()
          | Error `Timeout -> loop ()
          | exception Eio.Cancel.Cancelled _ -> `Stop_daemon
      in
      loop ())
