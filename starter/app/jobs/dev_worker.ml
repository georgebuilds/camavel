let run (env : Camavel.Env.t) ~stop =
  let job_registry = Job_registry.build env in
  let worker_id = Printf.sprintf "dev-%d" (Unix.getpid ()) in
  let rec loop () =
    if Eio.Promise.is_resolved stop then ()
    else
      let had_work =
        try
          match
            Camavel_db.Jobs.claim_next env.db ~worker_id
              ~queues:[ "default"; "mail" ] ~lease_s:30.0
          with
          | None -> false
          | Some rec_ ->
              (match
                 Camavel.Telemetry.worker_around_handler env.telemetry rec_
                   (fun () ->
                     Camavel_db.Jobs.run_record env.db job_registry rec_)
               with
              | Ok () -> ()
              | Error err_msg ->
                  Camavel.Telemetry.Log.warn ~component:"jobs.dev_worker"
                    ~event:"job.failed"
                    ~fields:
                      [
                        ("jobId", `Intlit (Int64.to_string rec_.id));
                        ("jobName", `String rec_.job_name);
                        ("error", `String err_msg);
                      ]
                    "Dev queue worker job failed");
              true
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn ->
            Camavel.Telemetry.Log.warn ~component:"jobs.dev_worker"
              ~event:"worker.error"
              ~fields:[ ("error", `String (Printexc.to_string exn)) ]
              "Dev queue worker error";
            false
      in
      if not had_work then
        Eio.Fiber.first
          (fun () -> Eio.Promise.await stop)
          (fun () -> Eio.Time.sleep env.clock 0.5);
      loop ()
  in
  loop ()
