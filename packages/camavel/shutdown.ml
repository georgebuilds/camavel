type trigger_reason = Running | Signal of int | Manual
type hook_outcome = [ `Completed of float | `Timed_out | `Failed of string ]

type t = {
  stop_p : unit Eio.Promise.t;
  stop_u : unit Eio.Promise.u;
  resolved : bool Atomic.t;
  draining : bool Atomic.t;
  reason : trigger_reason Atomic.t;
  drain_timeout_s : float;
  pipe_w : Unix.file_descr;
  pipe_closed : bool Atomic.t;
}

let resolve_once t =
  if Atomic.compare_and_set t.resolved false true then
    Eio.Promise.resolve t.stop_u ()

let stop_promise t = t.stop_p
let is_draining t = Atomic.get t.draining
let reason t = Atomic.get t.reason
let drain_timeout_s t = t.drain_timeout_s

let trigger t =
  ignore (Atomic.compare_and_set t.reason Running Manual);
  Atomic.set t.draining true;
  (if not (Atomic.get t.pipe_closed) then
     try ignore (Unix.single_write_substring t.pipe_w "m" 0 1) with _ -> ());
  resolve_once t

let with_graceful_shutdown ~sw ~clock ?(handle_signals = true) ~drain_timeout_s
    fn =
  if (not (Float.is_finite drain_timeout_s)) || drain_timeout_s <= 0.0 then
    invalid_arg
      "Camavel.Shutdown.with_graceful_shutdown: drain_timeout_s must be \
       positive";
  Eio.Switch.check sw;
  let stop_p, stop_u = Eio.Promise.create () in
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock pipe_r;
  Unix.set_nonblock pipe_w;
  let state =
    {
      stop_p;
      stop_u;
      resolved = Atomic.make false;
      draining = Atomic.make false;
      reason = Atomic.make Running;
      drain_timeout_s;
      pipe_w;
      pipe_closed = Atomic.make false;
    }
  in
  let prev_sigpipe = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  let prev_sigterm, prev_sigint =
    if handle_signals then
      let on_signal signum =
        ignore (Atomic.compare_and_set state.reason Running (Signal signum));
        Atomic.set state.draining true;
        try ignore (Unix.single_write_substring pipe_w "s" 0 1) with _ -> ()
      in
      let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle on_signal) in
      let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle on_signal) in
      (Some prev_term, Some prev_int)
    else (None, None)
  in
  Fun.protect
    ~finally:(fun () ->
      Atomic.set state.pipe_closed true;
      (match prev_sigterm with
      | Some prev -> Sys.set_signal Sys.sigterm prev
      | None -> ());
      (match prev_sigint with
      | Some prev -> Sys.set_signal Sys.sigint prev
      | None -> ());
      Sys.set_signal Sys.sigpipe prev_sigpipe;
      (try Unix.close pipe_r with Unix.Unix_error _ -> ());
      try Unix.close pipe_w with Unix.Unix_error _ -> ())
    (fun () ->
      Eio.Switch.run (fun inner_sw ->
          Eio.Fiber.fork_daemon ~sw:inner_sw (fun () ->
              let rec wait_loop () =
                if Atomic.get state.draining then ()
                else
                  match
                    Eio.Time.with_timeout clock 0.05 (fun () ->
                        Eio_unix.await_readable pipe_r;
                        Ok ())
                  with
                  | Ok () -> ()
                  | Error `Timeout -> wait_loop ()
              in
              wait_loop ();
              (try
                 let b = Bytes.create 16 in
                 ignore (Unix.read pipe_r b 0 16)
               with _ -> ());
              resolve_once state;
              `Stop_daemon);
          fn state))

let run_drain_hooks t ~clock hooks =
  Eio.Cancel.protect (fun () ->
      let deadline = Eio.Time.now clock +. t.drain_timeout_s in
      List.map
        (fun (name, hook) ->
          let started = Eio.Time.now clock in
          let remaining = deadline -. started in
          if remaining <= 0.0 then (name, `Timed_out)
          else
            try
              match
                Eio.Time.with_timeout clock remaining (fun () ->
                    hook ~timeout_s:remaining;
                    Ok ())
              with
              | Ok () ->
                  let elapsed = Float.max 0.0 (Eio.Time.now clock -. started) in
                  (name, `Completed elapsed)
              | Error `Timeout -> (name, `Timed_out)
            with exn -> (name, `Failed (Printexc.to_string exn)))
        hooks)
