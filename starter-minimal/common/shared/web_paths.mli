open Camavel_shared.Route

val home : (unit, Auth.public) t
val register_show : (unit, Auth.public) t
val register_store : (unit, Auth.public) t
val login_show : (unit, Auth.public) t
val login_store : (unit, Auth.public) t
val logout : (unit, Auth.authenticated) t
val forgot_password_show : (unit, Auth.public) t
val forgot_password_store : (unit, Auth.public) t
val reset_password_show : (unit, Auth.public) t
val reset_password_store : (unit, Auth.public) t
val html_register_show : (unit, Auth.public) t
val html_register_store : (unit, Auth.public) t
val html_login_show : (unit, Auth.public) t
val html_login_store : (unit, Auth.public) t
val html_logout : (unit, Auth.authenticated) t
val html_forgot_password_show : (unit, Auth.public) t
val html_forgot_password_store : (unit, Auth.public) t
val html_reset_password_show : (unit, Auth.public) t
val html_reset_password_store : (unit, Auth.public) t
val healthz : (unit, Auth.public) t
val all_meta : Meta.t list
