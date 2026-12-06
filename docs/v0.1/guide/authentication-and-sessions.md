---
title: Authentication and sessions
description: "Camavel Argon2id Executor_pool password hashing, database-backed Session_store with fixation rotation, SHA-256 password reset tokens, persistent auth throttling, and Auth_harness."
---

# Authentication and sessions

Camavel ships a full-stack account and session authentication layer built around multicore OCaml 5 domains, hashed server-side sessions, constant-time token verification, and persistent database rate buckets. Every primitive works identically on zero-Docker SQLite 3 WAL and canonical PostgreSQL 16.

## Core security invariants

Authentication in Camavel enforces five load-bearing invariants by default:

1. **Off-loop password hashing:** Argon2id hashing and verification execute inside `Eio.Executor_pool.t` (`env.executor_pool`), never on an Eio accept or request fiber and never while holding a pooled database connection inside `Camavel_db.Tx.t`.
2. **Hashed bearer secrets at rest:** Both session cookies (`sessions.id`) and password reset links (`password_reset_tokens.token_hash`) store only 64-character lowercase hex SHA-256 digests in the database so a read-only SQL leak does not expose live bearer credentials.
3. **Session fixation protection:** Registration, sign-in, password reset, and sign-out rotate both the session identifier and the CSRF secret (`Session.regenerate ~rotate_csrf:true` or `Session.invalidate`), atomically deleting retired `sessions.id` digests.
4. **Anti-enumeration parity:** Sign-in runs a full Argon2id verification against a startup-computed `dummy_hash` when an email is unknown, and password-reset requests return the same response shape whether or not an account exists.
5. **Constant-time comparisons and redaction:** Derived Argon2id tags, reset token hashes, and CSRF digests compare with `Eqaf.equal`. Formatters for `Password.encoded_hash` (`<ARGON2ID_HASH>`), `Reset_token.raw_token` (`<REDACTED>`), and `Session.Codec.codec` (`<REDACTED>`) redact sensitive values automatically.

## Argon2id password hashing on `Executor_pool`

`Camavel.Auth.Password` implements PHC-formatted Argon2id v1.3 (`$argon2id$v=19$m=19456,t=2,p=1$...`) using `Password.owasp_production` (`m_cost_kib = 19_456`, `t_cost = 2`, `parallelism = 1`, `hash_len = 32`, `salt_len = 16` from `Mirage_crypto_rng.generate`).

- `Password.validate_plain` enforces `12` to `128` UTF-8 bytes without silently truncating Unicode characters or spaces, and rejects NUL bytes.
- `Password.hash` and `Password.verify` require `~pool:Eio.Executor_pool.t` and submit work via `Eio.Executor_pool.submit_exn pool ~weight:1.0`.
- `Password.verify_user_or_dummy` executes a real `Executor_pool` Argon2id verification against `dummy_hash` when `stored_hash` is `None`, returning `false` with matching latency.
- `Password.needs_rehash` is a pure check returning `true` when an encoded hash uses weaker cost parameters, enabling `Camavel.Auth.login` to transparently rehash legacy passwords on sign-in.
- On Linux, `camavel.argon2_preload` prevents `ld --as-needed` from dropping `libargon2` symbols in both native and bytecode builds.

```ocaml check
let verify_and_check_upgrade
    ~(pool : Eio.Executor_pool.t)
    ~(dummy_hash : Camavel.Auth.Password.encoded_hash)
    ~(stored_hash : string option)
    (plaintext : string) : bool * bool =
  let matched =
    Camavel.Auth.Password.verify_user_or_dummy ~pool ~dummy_hash ~stored_hash
      plaintext
  in
  let should_upgrade =
    match stored_hash with
    | Some h when matched ->
        Camavel.Auth.Password.needs_rehash
          ~target_cost:Camavel.Auth.Password.owasp_production h
    | _ -> false
  in
  (matched, should_upgrade)
```

## Pluggable sessions and fixation rotation

`Camavel_http.Session_store` supports three interchangeable drivers selected by `SESSION_DRIVER`:

| `SESSION_DRIVER` | Constructor | Storage model | Best use case |
| --- | --- | --- | --- |
| `database` (default) | `Session_store.database ~pool` | 64-hex CSPRNG cookie token; SHA-256 digest in `sessions.id` | Production multi-node apps, immediate logout and password-reset revocation |
| `cookie` | `Session_store.cookie_aead ~codec` | ChaCha20-Poly1305 AEAD encrypted cookie (`<= 4096` bytes) | Stateless deployments without server-side session rows |
| `memory` | `Session_store.in_memory` | Process-local table | Fast isolated unit and feature tests |

With `SESSION_DRIVER=database` and `SESSION_DRIVER=cookie`, `Session_store.ttl_policy` enforces both sliding idle timeouts and non-sliding absolute lifetimes measured from `created_at`:

- Standard sessions: `idle_ttl_s = 7_200` (2 hours) capped by `absolute_ttl_s = 86_400` (24 hours).
- `remember_me` sessions: `remember_idle_ttl_s = 2_592_000` (30 days) capped by `remember_absolute_ttl_s = 2_592_000` (30 days).

On every privilege transition, `Camavel.Auth` calls `Session.regenerate ~rotate_csrf:true session` (or `Session.invalidate session` on sign-out). When `Session_store.Middleware.wrap` persists the response, it drains `Session.drain_retired_token_hashes session` and deletes all retired `sessions.id` rows inside `Camavel_db.Tx.transaction` before upserting the newly issued digest.

## Password resets and anti-enumeration

`Camavel.Auth.Reset_token` manages single-use password resets over the `password_reset_tokens` table:

- `Reset_token.issue_tx` marks any prior unconsumed tokens for the user as consumed, draws 32 CSPRNG bytes encoded as a 43-character unpadded URL-safe Base64 `raw_token`, stores only `Reset_token.token_hash_sha256 raw_token` (`64` hex characters), and sets a default 60-minute expiry (`default_ttl_s = 3_600`).
- `Camavel.Auth.request_password_reset` runs a constant-shape dummy digest step when an email address is unknown and returns `Ok None` so the controller displays an identical confirmation message without revealing whether the account exists.
- `Reset_token.verify_and_consume_tx` runs an explicit `Eqaf.equal` digest check and executes an atomic conditional `UPDATE password_reset_tokens SET consumed_at = ? WHERE id = ? AND consumed_at IS NULL AND expires_at > ?`.
- `Camavel.Auth.reset_password` hashes the replacement password on `env.executor_pool` before opening the database transaction, then atomically consumes the token, updates `users.password_hash`, calls `Session_store.revoke_user_sessions_tx` to sign out all other devices, and rotates the caller's session and CSRF secret.

## Persistent auth throttling (`429`)

`Camavel.Auth.Throttle` persists fixed-window counters in `auth_rate_buckets` so rate limits hold across restarts and worker processes. Raw client IP addresses and probed email addresses are never stored in plaintext: `Throttle.derive_bucket_key` hashes each normalized subject with HMAC-SHA256 using a dedicated subkey derived from `APP_KEY` (`context = "camavel.auth.throttle.v1"`).

Default `Throttle.default_policy` limits:

| Scope | Rule field | Default limit | Window |
| --- | --- | --- | --- |
| `login:ip` | `login_per_ip` | `20` attempts | `60` s |
| `login:acct` | `login_per_account` | `5` attempts | `300` s |
| `register:ip` | `register_per_ip` | `10` attempts | `300` s |
| `reset_req:ip` | `reset_request_per_ip` | `10` attempts | `900` s |
| `reset_req:acct` | `reset_request_per_account` | `3` attempts | `900` s |
| `reset_consume:ip` | `reset_consume_per_ip` | `10` attempts | `900` s |

When a bucket is exceeded, `Throttle.hit` returns ``Error (`Rate_limited { scope; retry_after_s })``. `Throttle.json_429_response` and `Throttle.with_retry_after_headers` emit HTTP `429 Too Many Requests` with `Retry-After: <seconds>`. In `Camavel.Auth.login`, `login_per_account` is keyed on `(client_ip, email)` (with a separate high global per-account credential-stuffing ceiling) and failed attempts only are charged so an unauthenticated attacker from another IP cannot lock out a legitimate user's account; successful sign-in calls `Throttle.clear_bucket` on the `(client_ip, email)` bucket.

## Migration `0005` and `Auth_harness`

Migration `0005_create_password_resets_and_auth_throttles.sql` (paired with `0005_create_password_resets_and_auth_throttles.sqlite.sql`) creates `password_reset_tokens` (with `ON DELETE CASCADE` to `users`, a 64-character `CHECK` constraint on `token_hash`, and indexes on `user_id` and `expires_at`) and `auth_rate_buckets` (with `attempts >= 0` and an index on `reset_at`).

For fast, deterministic feature tests, `Camavel_test.Auth_harness` provides:

- `Auth_harness.fast_password_cost` (`m_cost_kib = 1_024`, `t_cost = 1`, `parallelism = 1`), exercising the exact same PHC parser, `Executor_pool` dispatch, and `Eqaf.equal` path as production without slowing down test suites.
- `Auth_harness.acting_as`, which creates a persisted session in `Session.Store.t` and seeds both the session cookie and `XSRF-TOKEN` into `Camavel_test.Test_client.t`.
- `Auth_harness.extract_reset_token_from_mail`, which parses the `token=` query parameter directly from a captured reset email.

```ocaml check
let configure_database_sessions_and_throttle
    ~(pool : Camavel_db.Pool.t)
    ~(app_key : Camavel.Secret.t)
    ~(now : Ptime.t)
    ~(email : string) =
  let _store : Camavel_http.Session.Store.t =
    Camavel_http.Session_store.database ~pool
      ~policy:Camavel_http.Session_store.default_ttl_policy
      ~cookie_name:"camavel_session" ()
  in
  let _fast_cost : Camavel.Auth.Password.cost =
    Camavel_test.Auth_harness.fast_password_cost
  in
  let bucket_key =
    Camavel.Auth.Throttle.derive_bucket_key ~app_key ~scope:"login:acct"
      ~subject:email
  in
  let check =
    Camavel.Auth.Throttle.hit pool ~app_key ~now
      ~rule:Camavel.Auth.Throttle.default_policy.login_per_account
      ~subject:email
  in
  (bucket_key, check)
```

Continue with [Chapter 2: Accounts and session auth](/v0.1/tutorial/02-accounts-and-auth) and [Environment variables](/v0.1/reference/configuration).
