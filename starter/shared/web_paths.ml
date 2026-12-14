open Camavel_shared.Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let attachment_id_param =
  Param.id ~name:"attachment_id" (module Ids.Attachment_id)

let posts_index =
  make ~name:"posts.index" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated (Path.s "posts")

let posts_create =
  make ~name:"posts.create" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" / "create")

let posts_store =
  make ~name:"posts.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated (Path.s "posts")

let posts_edit =
  make ~name:"posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "edit")

let posts_update =
  make ~name:"posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)

let posts_delete =
  make ~name:"posts.delete" ~group:Group.Web ~meth:Method.DELETE
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)

let posts_publish =
  make ~name:"posts.publish" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Verified
    Path.(s "posts" /: post_id_param / "publish")

let post_attachments_store =
  make ~name:"post_attachments.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "attachments")

let post_attachments_download =
  make ~name:"post_attachments.download" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(
      s "posts" /: post_id_param / "attachments" /+: attachment_id_param
      / "download")

let post_attachments_delete =
  make ~name:"post_attachments.delete" ~group:Group.Web ~meth:Method.DELETE
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "attachments" /+: attachment_id_param)

let html_posts_index =
  make ~name:"html.posts.index" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "posts")

let html_posts_store =
  make ~name:"html.posts.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "html" / "posts")

let html_posts_edit =
  make ~name:"html.posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param / "edit")

let html_posts_update =
  make ~name:"html.posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param)

let html_post_attachments_store =
  make ~name:"html.post_attachments.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param / "attachments")

let html_post_attachments_delete =
  make ~name:"html.post_attachments.delete" ~group:Group.Web ~meth:Method.DELETE
    ~access:Auth.Authenticated
    Path.(
      s "html" / "posts" /: post_id_param / "attachments"
      /+: attachment_id_param)

let posts_html_index = html_posts_index
let posts_html_edit = html_posts_edit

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

let billing_settings =
  make ~name:"settings.billing" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing")

let billing_checkout =
  make ~name:"settings.billing.checkout" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "checkout")

let billing_portal =
  make ~name:"settings.billing.portal" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "portal")

let billing_swap =
  make ~name:"settings.billing.swap" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "swap")

let billing_quantity =
  make ~name:"settings.billing.quantity" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "quantity")

let billing_cancel =
  make ~name:"settings.billing.cancel" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "cancel")

let billing_resume =
  make ~name:"settings.billing.resume" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "resume")

let billing_invoice_hosted =
  make ~name:"settings.billing.invoice_hosted" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "settings" / "billing" / "invoices" / "hosted")

let html_billing_settings =
  make ~name:"html.settings.billing" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "settings" / "billing")

let stripe_webhook =
  make ~name:"webhooks.stripe" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public
    Path.(s "webhooks" / "stripe")

let healthz =
  make ~name:"healthz" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    (Path.s "healthz")

let all_meta =
  [
    meta posts_index;
    meta posts_create;
    meta posts_store;
    meta posts_edit;
    meta posts_update;
    meta posts_delete;
    meta posts_publish;
    meta post_attachments_store;
    meta post_attachments_download;
    meta post_attachments_delete;
    meta html_posts_index;
    meta html_posts_store;
    meta html_posts_edit;
    meta html_posts_update;
    meta html_post_attachments_store;
    meta html_post_attachments_delete;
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
    meta billing_settings;
    meta billing_checkout;
    meta billing_portal;
    meta billing_swap;
    meta billing_quantity;
    meta billing_cancel;
    meta billing_resume;
    meta billing_invoice_hosted;
    meta html_billing_settings;
    meta stripe_webhook;
  ]
