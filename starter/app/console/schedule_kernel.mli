val build : unit -> Camavel.Schedule.Registry.t
(** Registers the starter application's recurring maintenance tasks:
    - [framework.cache.prune_expired] (every 15 minutes, overlap-safe)
    - [framework.rate_limits.prune_expired] (every 15 minutes, overlap-safe)
    - [framework.sessions.prune_expired] (every 15 minutes, overlap-safe)
    - [framework.auth_throttles.prune_expired] (hourly, overlap-safe)
    - [framework.sanctum.prune_tokens] (daily at midnight, overlap-safe) *)
