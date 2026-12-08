open Camavel_shared.Route

let home =
  make ~name:"home" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    Path.root

let register_show =
  make ~name:"register.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public (Path.s "register")

let register_store =
  make ~name:"register.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public (Path.s "register")

let login_show =
  make ~name:"login.show" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    (Path.s "login")

let login_store =
  make ~name:"login.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public (Path.s "login")

let logout =
  make ~name:"logout" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated (Path.s "logout")

let forgot_password_show =
  make ~name:"forgot_password.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public (Path.s "forgot-password")

let forgot_password_store =
  make ~name:"forgot_password.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public (Path.s "forgot-password")

let reset_password_show =
  make ~name:"reset_password.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public (Path.s "reset-password")

let reset_password_store =
  make ~name:"reset_password.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public (Path.s "reset-password")

let html_register_show =
  make ~name:"html.register.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public
    Path.(s "html" / "register")

let html_register_store =
  make ~name:"html.register.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public
    Path.(s "html" / "register")

let html_login_show =
  make ~name:"html.login.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public
    Path.(s "html" / "login")

let html_login_store =
  make ~name:"html.login.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public
    Path.(s "html" / "login")

let html_logout =
  make ~name:"html.logout" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "html" / "logout")

let html_forgot_password_show =
  make ~name:"html.forgot_password.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public
    Path.(s "html" / "forgot-password")

let html_forgot_password_store =
  make ~name:"html.forgot_password.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public
    Path.(s "html" / "forgot-password")

let html_reset_password_show =
  make ~name:"html.reset_password.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public
    Path.(s "html" / "reset-password")

let html_reset_password_store =
  make ~name:"html.reset_password.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public
    Path.(s "html" / "reset-password")

let healthz =
  make ~name:"healthz" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    (Path.s "healthz")

let all_meta =
  [
    meta home;
    meta register_show;
    meta register_store;
    meta login_show;
    meta login_store;
    meta logout;
    meta forgot_password_show;
    meta forgot_password_store;
    meta reset_password_show;
    meta reset_password_store;
    meta html_register_show;
    meta html_register_store;
    meta html_login_show;
    meta html_login_store;
    meta html_logout;
    meta html_forgot_password_show;
    meta html_forgot_password_store;
    meta html_reset_password_show;
    meta html_reset_password_store;
  ]
