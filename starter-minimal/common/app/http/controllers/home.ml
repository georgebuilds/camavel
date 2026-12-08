module Http = Camavel_http
module Inertia = Camavel_inertia
module Route = Camavel_shared.Route
module Web_paths = Starter_shared.Web_paths
module Home_contract = Starter_shared.Home_contract

let home_page =
  Inertia.Page.make ~component:"Home" ~props:Home_contract.home_page_contract

let show (ctx : Context.t) () req =
  let session = Context.session_exn req in
  Http.Session.touch session;
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Welcome" home_page
    {
      app_name = ctx.env.config.app_name;
      login_url = Route.url Web_paths.login_show ();
      register_url = Route.url Web_paths.register_show ();
    }
