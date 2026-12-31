let run (env : Camavel.Env.t) =
  let registry = Starter_app.Jobs.Job_registry.build env in
  let rec loop ran =
    match
      Camavel_db.Jobs.claim_next env.db ~worker_id:"queued-mail-test"
        ~queues:[ "mail" ] ~lease_s:30.0
    with
    | None -> ran
    | Some record -> (
        match Camavel_db.Jobs.run_record env.db registry record with
        | Ok () -> loop (ran + 1)
        | Error reason -> failwith ("queued mail job failed: " ^ reason))
  in
  loop 0
