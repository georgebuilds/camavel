open Camavel_shared.Route

val healthz : (unit, Auth.public) t
val readyz : (unit, Auth.public) t
val all_meta : Meta.t list
