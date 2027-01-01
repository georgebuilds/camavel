---
title: Redis and Valkey driver
description: "Use the isolated camavel_driver_redis MIT overlay for pure-OCaml Eio RESP3 caching, Redis-backed sessions, atomic Lua EVALSHA sliding-window rate limits, multi-node realtime brokers, and worker wakeups."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
</script>

# Redis and Valkey driver

`camavel_driver_redis` is an isolated MIT driver overlay under `drivers/redis/` that speaks native RESP3 directly over Eio TCP sockets against Redis 7+ and Valkey 8+. It does not add any dependency to the default zero-Docker starter workspace, does not link C libraries such as `hiredis` or OpenSSL, and does not require a server PPX.

## Install and workspace layout (`camavel_driver_redis`)

The default workspace builds without Redis. Enable the optional overlay workspace (`dune-workspace.drivers`) when your application runs multiple web nodes or shares rate limits, sessions, or realtime events across processes:

```bash
dune build @install
OCAMLPATH="$PWD/_build/install/default/lib" dune build \
  --workspace "$PWD/dune-workspace.drivers" --root drivers @all @runtest
```

Verify that the default minimum package closure stays completely free of Redis dependencies:

```bash
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
python3 scripts/audit-licenses.py --mode redis-overlay --package camavel_driver_redis --dune-dir drivers/redis --workspace dune-workspace.drivers --json
```

## Configuration and TLS

Decode Redis settings applicatively from environment variables or parse a `redis://` / `rediss://` URI directly. Passwords are always wrapped in `Camavel.Secret.t` and format as `<REDACTED>` in logs and diagnostics.

| Environment variable | Default | Purpose |
| --- | --- | --- |
| `REDIS_URL` | Required | `redis://[user:pass@]host[:port][/db]` or `rediss://...` (`0 <= db <= 15`) |
| `REDIS_KEY_PREFIX` | `camavel` | Key namespace prefix shared across cache, sessions, rate limits, and pub/sub |
| `REDIS_POOL_SIZE` | `8` | Bounded connection pool size (`1 <= pool_size <= 256`) |
| `REDIS_CONNECT_TIMEOUT_MS` | `5000` | Socket connect and RESP3 `HELLO 3` timeout in milliseconds |
| `REDIS_COMMAND_TIMEOUT_MS` | `5000` | Per-command read/write timeout in milliseconds |

For `rediss://` connections, install `camavel_driver_tls` and pass the result of `Camavel_driver_tls.tls_upgrader ()` as `~tls_upgrader` to `Redis_client.create`. It verifies the certificate chain against the operating system's trust store, or the bundle in `SSL_CERT_FILE`, and checks that the certificate covers the host name. If a `rediss://` URI is provided without `?tls_upgrader`, the driver fails closed instead of falling back to plaintext TCP.

```ocaml
open Camavel_driver_redis

let decode_redis_config () =
  let src =
    Camavel.Config.Source.of_assoc
      [
        ("REDIS_URL", "redis://default:s3cr3t@127.0.0.1:6379/1");
        ("REDIS_KEY_PREFIX", "acme_prod");
        ("REDIS_POOL_SIZE", "16");
      ]
  in
  match Redis_config.decode src with
  | Ok cfg ->
      let redacted = Format.asprintf "%a" Redis_config.pp cfg in
      assert (not (String.contains redacted '3'));
      Ok cfg
  | Error err -> Error err
```

## Wiring cache, sessions, rate limiting, and realtime

`camavel_driver_redis` plugs directly into the core `Camavel.Cache.Driver`, `Camavel_http.Session_store.Driver`, `Camavel_http.Rate_limit.Driver`, `Camavel_http.Realtime.Broker.Driver`, and `Camavel_db.Worker.wakeup_hook` interfaces.

```ocaml
open Camavel_driver_redis

let wire_redis_backends ~sw ~net ~clock (cfg : Redis_config.t) =
  match Redis_client.create ~sw ~net ~clock cfg with
  | Error err -> Error err
  | Ok client ->
      (* 1. Multi-instance cache with per-process single-flight coalescing *)
      let l2_cache =
        Redis_cache.create ~prefix:cfg.key_prefix client |> Redis_cache.to_cache
      in
      let tiered_cache =
        Camavel.Cache.Tiered.make
          ~l1:(Camavel.Cache.in_memory ~clock ())
          ~l2:l2_cache
          ~l1_max_ttl_s:5.0
      in

      (* 2. Session store storing only SHA-256 cookie token digests *)
      let sessions = Redis_session_store.create ~prefix:cfg.key_prefix client in
      let session_store = Redis_session_store.to_store sessions in
      let on_password_reset = Redis_session_store.on_password_reset sessions in

      (* 3. Atomic Lua EVALSHA sliding-window rate limiter *)
      let rate_limit_store =
        Redis_rate_limit.create ~clock ~prefix:cfg.key_prefix client
        |> Redis_rate_limit.to_store
      in

      (* 4. Cross-node pub/sub realtime broker with bounded Last-Event-ID replay *)
      let broker_res =
        Redis_broker.create ~sw ~net ~clock client
        |> Result.map Redis_broker.to_broker
      in

      (* 5. Worker wakeup hook for low-latency job polling on SQLite or PostgreSQL *)
      let wakeup_hook = Redis_wakeup.worker_hook ~net ~clock ~config:cfg () in

      Ok (tiered_cache, session_store, on_password_reset, rate_limit_store, broker_res, wakeup_hook)
```

Pass the returned hook to `Camavel.Auth.create ~env ~repo ~on_password_reset ()`. Existing Redis applications must wire this explicitly. The default reset transaction deletes SQL sessions only. If you already have a reset hook, call both with the same transaction and user ID. The Redis hook raises on failure so the password change rolls back. Redis deletions cannot be undone if SQL later rolls back.

Core driver seams remain directly usable in the default workspace without the overlay:

```ocaml check
let build_tiered_cache ~clock ~(l2 : Camavel.Cache.t) =
  assert (Camavel.Cache.locality l2 = Camavel.Cache.Shared_multi_instance);
  Camavel.Cache.Tiered.make
    ~l1:(Camavel.Cache.in_memory ~clock ())
    ~l2
    ~l1_max_ttl_s:5.0
```

### Security and operational guarantees

- **Cache locality and single-flight:** `Redis_cache.to_cache` registers `Camavel.Cache.Shared_multi_instance`, supports atomic Lua `INCRBY` + `PEXPIRE`, coalesces concurrent misses per process in `remember`, and flushes only keys matching its prefix via `SCAN` + `UNLINK` instead of `FLUSHDB`.
- **Sessions:** `Redis_session_store` never stores raw cookie tokens in Redis. Every key is keyed by `Session.sha256_token`, retired token hashes are removed atomically on fixation rotation, idle/absolute/`remember_me` TTL policies match the SQL store, and `Redis_session_store.revoke_user_sessions` revokes every session belonging to a user across all nodes.
- **Session outages:** A read that finds a closed pooled connection is retried once on a new connection, so a Redis restart does not sign users out. When Redis still cannot be read, the session middleware answers `503` with `Retry-After: 5` and leaves the session cookie unchanged. A custom session driver gets the same behavior by raising `Camavel_http.Session_store.Unavailable`.
- **Rate limits:** `Redis_rate_limit` executes a single-RTT atomic sorted-set sliding-window Lua script via `EVALSHA` with automatic `NOSCRIPT` fallback to `EVAL` and deterministic `Retry-After` calculations.
- **Broker reconnect and worker wakeups:** `Redis_broker` maintains a dedicated RESP3 subscriber connection that reconnects with exponential backoff and re-subscribes active channels automatically. `Redis_wakeup.worker_hook` forwards Redis `PUBLISH` wakeups into `Camavel_db.Worker.run ~wakeup_hook`, keeping the SQL table as the durable source of truth.

## Offline testing and live server verification

`drivers/redis/test` ships an in-process Eio `Resp3_mock_server` implementing `HELLO 3`, `AUTH`, `SELECT`, `PING`, `GET`/`SET`/`DEL`/`UNLINK`/`SCAN`/`EXPIRE`/`PTTL`, `SADD`/`SMEMBERS`/`SREM`, `RPUSH`/`LRANGE`/`LTRIM`, `SUBSCRIBE`/`UNSUBSCRIBE`/`PUBLISH`, and `EVALSHA`/`EVAL` with `NOSCRIPT` simulation. The full test suite runs completely offline during `opam-repo-ci`. To also verify against a live Redis 7 or Valkey 8 daemon, set `REDIS_URL` before running the driver tests:

```bash
REDIS_URL=redis://127.0.0.1:6379/15 \
OCAMLPATH="$PWD/_build/install/default/lib" \
dune exec --workspace "$PWD/dune-workspace.drivers" --root drivers \
  --context drivers_overlay -- redis/test/redis_driver_test.exe
```

Browse the full module signatures in the <a :href="withBase('/api/camavel_driver_redis/index.html')" target="_self"><code>camavel_driver_redis</code> API reference</a>.
