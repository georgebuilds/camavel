(** Opt-in operator incident drill endpoints enabled exclusively when
    [CAMAVEL_ENABLE_CHAOS_PROBES=true]. Disabled across normal dev, test, and
    production runs. *)

val is_enabled : (string -> string option) -> bool

val set_simulated_db_outage : bool -> unit
(** Toggles an atomic readiness fault flag consulted alongside [Pool.ping]
    during production drills so [/readyz] transitions deterministically to [503]
    and recovers to [200] when cleared. *)

val middleware :
  enabled:bool ->
  env:Camavel.Env.t ->
  raw_canary_summary:string ->
  Camavel_http.Middleware.t
(** Returns [next] unchanged when [enabled = false]. When [enabled = true]:
    - [POST /_drill/unhandled-exn]: executes a real [Camavel_db.Tx.run] query
      against [support_teams] (emitting a correlated [db.query] NDJSON record)
      and raises [Failure] embedding [raw_canary_summary].
    - [POST /_drill/db-outage?active=true|false]: toggles simulated readiness
      outage for [/readyz] transition verification. *)
