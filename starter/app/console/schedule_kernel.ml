let ptime_of_clock clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some pt -> pt
  | None -> Ptime.epoch

let build () =
  let open Camavel.Schedule in
  Registry.of_list_exn
    [
      Task.inline ~name:"framework.cache.prune_expired"
        ~description:"Delete expired rows from cache_entries"
        ~schedule:Cron.every_fifteen_minutes
        ~overlap:(Without_overlapping { lease_s = 300 })
        (fun env ->
          ignore
            (Camavel.Cache.Sql.prune_expired ~now:(ptime_of_clock env.clock)
               env.db);
          Ok ());
      Task.inline ~name:"framework.rate_limits.prune_expired"
        ~description:"Delete expired rows from rate_limit_windows"
        ~schedule:Cron.every_fifteen_minutes
        ~overlap:(Without_overlapping { lease_s = 300 })
        (fun env ->
          ignore
            (Camavel_http.Rate_limit.prune_expired
               ~now:(ptime_of_clock env.clock) env.db);
          Ok ());
      Task.inline ~name:"framework.sessions.prune_expired"
        ~description:"Delete expired rows from sessions"
        ~schedule:Cron.every_fifteen_minutes
        ~overlap:(Without_overlapping { lease_s = 300 })
        (fun env ->
          ignore
            (Camavel_http.Session_store.prune_expired env.db
               ~now:(ptime_of_clock env.clock));
          Ok ());
      Task.inline ~name:"framework.auth_throttles.prune_expired"
        ~description:"Delete expired rows from auth_rate_buckets"
        ~schedule:Cron.hourly_at_top
        ~overlap:(Without_overlapping { lease_s = 300 })
        (fun env ->
          ignore
            (Camavel.Auth.Throttle.prune_expired env.db
               ~now:(ptime_of_clock env.clock));
          Ok ());
      Task.inline ~name:"framework.sanctum.prune_tokens"
        ~description:
          "Delete expired and revoked token rows and old audit events"
        ~schedule:Cron.daily_midnight
        ~overlap:(Without_overlapping { lease_s = 300 })
        (fun env ->
          match
            Camavel_sanctum.Prune.run ~pool:env.db
              ~now:(ptime_of_clock env.clock)
              ~retention_days:(Camavel_sanctum.Prune.retention_days_from_env ())
              ~event_retention_days:
                (Camavel_sanctum.Prune.event_retention_days_from_env ())
              ~dry_run:false ()
          with
          | Ok _ -> Ok ()
          | Error (`Invalid_retention message) -> Error message
          | Error `Transaction_failed -> Error "token prune transaction failed");
    ]
