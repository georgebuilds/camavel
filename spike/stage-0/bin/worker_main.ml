open Cmdliner

let median floats =
  let arr = Array.of_list floats in
  let n = Array.length arr in
  if n = 0 then
    None
  else (
    Array.sort Float.compare arr;
    if n mod 2 = 1 then
      Some arr.(n / 2)
    else
      Some ((arr.((n / 2) - 1) +. arr.(n / 2)) /. 2.0))

let run_cli database_url queues_csv concurrency poll_interval_s lease_s
    heartbeat_s max_jobs enable_pg_listen json_out =
  let uri = Uri.of_string database_url in
  let queues =
    String.split_on_char ',' queues_csv
    |> List.map String.trim
    |> List.filter (fun s -> s <> "")
  in
  App.Jobs.Notify_post_published.clear_deliveries_for_test ();
  let summary, latencies =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let clock = Eio.Stdenv.clock env in
    let pool_cfg =
      App.Framework.Db.default_config
        ~max_size:(max 2 (concurrency + 1))
        ~application_name:"camavel_spike_worker"
        uri
    in
    App.Framework.Db.Pool.with_pool
      ~sw
      ~clock
      ~stdenv:(env :> Eio_unix.Stdenv.base)
      ~config:pool_cfg
      (fun pool ->
        let registry = App.Framework.Jobs.Registry.create () in
        App.Framework.Jobs.Registry.register registry
          (App.Jobs.Notify_post_published.make_spec ~lease_s ());
        let worker_cfg : App.Framework.Jobs.worker_config =
          {
            worker_id = Printf.sprintf "spike-worker-%d" (Unix.getpid ());
            queues;
            concurrency;
            poll_interval_s;
            heartbeat_interval_s = heartbeat_s;
            drain_timeout_s = 5.0;
            max_jobs;
            enable_pg_listen;
          }
        in
        let listen_uri = if enable_pg_listen then Some uri else None in
        let s =
          App.Framework.Jobs.run_worker ~sw ~clock ~pool ~listen_uri ~registry
            ~config:worker_cfg
        in
        s, App.Jobs.Notify_post_published.delivery_latencies_ms ())
  in
  let med_opt = median latencies in
  if json_out then (
    let med_json =
      match med_opt with
      | None -> `Null
      | Some m -> `Float (Float.round (m *. 100.0) /. 100.0)
    in
    let payload =
      `Assoc
        [
          "schemaVersion", `Int 1;
          "claimed", `Int summary.claimed;
          "succeeded", `Int summary.succeeded;
          "retried", `Int summary.retried;
          "failedTerminal", `Int summary.failed_terminal;
          "listenWakeups", `Int summary.listen_wakeups;
          "pollWakeups", `Int summary.poll_wakeups;
          "medianLatencyMs", med_json;
          ( "deliveries",
            `List
              (List.map
                 (fun s -> `String s)
                 (App.Jobs.Notify_post_published.deliveries ())) );
        ]
    in
    print_endline (Yojson.Safe.to_string payload))
  else
    Printf.printf
      "spike-worker finished: claimed=%d succeeded=%d retried=%d failed=%d listen_wakeups=%d poll_wakeups=%d\n"
      summary.claimed summary.succeeded summary.retried summary.failed_terminal
      summary.listen_wakeups summary.poll_wakeups

let database_url_arg =
  let doc = "Database connection URI (postgresql:// or sqlite3://)." in
  Arg.(required & opt (some string) None & info [ "database-url" ] ~docv:"URI" ~doc)

let queues_arg =
  let doc = "Comma-separated queue names." in
  Arg.(value & opt string "default" & info [ "queues" ] ~docv:"QUEUES" ~doc)

let concurrency_arg =
  let doc = "Concurrent worker fibers." in
  Arg.(value & opt int 2 & info [ "concurrency" ] ~docv:"N" ~doc)

let poll_interval_arg =
  let doc = "Fallback poll interval in seconds." in
  Arg.(value & opt float 1.0 & info [ "poll-interval" ] ~docv:"SECONDS" ~doc)

let lease_s_arg =
  let doc = "Job lease duration in seconds." in
  Arg.(value & opt float 30.0 & info [ "lease-s" ] ~docv:"SECONDS" ~doc)

let heartbeat_s_arg =
  let doc = "Lease renewal heartbeat interval in seconds." in
  Arg.(value & opt float 10.0 & info [ "heartbeat-s" ] ~docv:"SECONDS" ~doc)

let max_jobs_arg =
  let doc = "Exit cleanly after claiming N jobs." in
  Arg.(value & opt (some int) None & info [ "max-jobs" ] ~docv:"N" ~doc)

let enable_pg_listen_arg =
  let doc = "Enable dedicated libpq LISTEN wakeup fiber on PostgreSQL." in
  Arg.(value & flag & info [ "enable-pg-listen" ] ~doc)

let json_arg =
  let doc = "Emit structured JSON summary on stdout." in
  Arg.(value & flag & info [ "json" ] ~doc)

let cmd =
  let info = Cmd.info "spike-worker" ~doc:"Camavel durable job worker" in
  Cmd.v info
    Term.(
      const run_cli $ database_url_arg $ queues_arg $ concurrency_arg
      $ poll_interval_arg $ lease_s_arg $ heartbeat_s_arg $ max_jobs_arg
      $ enable_pg_listen_arg $ json_arg)

let () = exit (Cmd.eval cmd)
