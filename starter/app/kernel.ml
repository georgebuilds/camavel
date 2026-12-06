let health_route : Camavel_shared.Route.Meta.t =
  {
    name = "healthz";
    group = Camavel_shared.Route.Group.Web;
    meth = Camavel_shared.Route.Method.GET;
    access = "public";
    pattern = "/healthz";
    params = [];
  }

let app =
  Camavel.Application.empty ~app_name:"camavel-starter"
  |> Camavel.Application.with_routes [ health_route ]
  |> Camavel.Application.with_migrations
       (Camavel_migrations.Migration_source.make
          ~directory:"database/migrations" ())

let canary_summary = Starter_shared.Canary.summary

let register_queries () =
  ignore Camavel_db.Jobs.enqueue;
  Camavel.Auth.ensure_registered ();
  Camavel.Mail.ensure_registered ();
  Models.Accounts.ensure_registered ();
  Models.Publishing.ensure_registered ();
  Models.Attachments.ensure_registered ();
  Jobs.Notify_post_published.ensure_registered ()
