let app =
  Camavel.Application.empty ~app_name:"changelog"
  |> Camavel.Application.with_routes Application.route_meta
  |> Camavel.Application.with_migrations
       (Camavel_migrations.Migration_source.make
          ~directory:"database/migrations" ())

let canary_summary = Changelog_shared.Canary.summary

let register_queries () =
  Camavel_db.Pool.ensure_registered ();
  Camavel_db.Jobs.ensure_registered ();
  Camavel_db.Failed_jobs.ensure_registered ();
  Camavel.Auth.ensure_registered ();
  Camavel.Mail.ensure_registered ();
  Camavel.Cache.Sql.register_queries ();
  Camavel_http.Rate_limit.Store.register_queries ();
  Camavel.Schedule.register_queries ();
  Models.Accounts.ensure_registered ();
  Models.Publishing.ensure_registered ();
  Models.Attachments.ensure_registered ();
  Models.Changelog.ensure_registered ();
  Jobs.Notify_post_published.ensure_registered ()
