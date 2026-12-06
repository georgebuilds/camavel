val resolve_app_binary : ?app_bin:string -> unit -> (string, string) result

val run_app_json :
  app_bin:string -> args:string list -> (int * Yojson.Safe.t, string) result
