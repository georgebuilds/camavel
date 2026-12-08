open Camavel_shared.Route

let healthz =
  make ~name:"healthz" ~group:Group.Api ~meth:Method.GET ~access:Auth.Public
    (Path.s "healthz")

let readyz =
  make ~name:"readyz" ~group:Group.Api ~meth:Method.GET ~access:Auth.Public
    (Path.s "readyz")

let all_meta = [ meta healthz; meta readyz ]
