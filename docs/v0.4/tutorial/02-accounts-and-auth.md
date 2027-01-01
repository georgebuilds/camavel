---
title: "Chapter 2: Accounts and session auth"
description: "Walk through migration 0005, Argon2id hashing on Eio.Executor_pool.t, database-backed Session_store fixation rotation, SHA-256 reset tokens, persistent auth throttling, and Inertia/HTMX auth flows."
---

# Chapter 2: Accounts and session auth

## Goal and prerequisites

In this chapter you wire full account registration, sign-in, sign-out, password reset, and brute-force rate limiting for the Team Publishing App. You start from the scaffolded workspace verified in [Chapter 1: Setup and migrations](/v0.4/tutorial/01-setup-and-migrations) with either SQLite 3 WAL or PostgreSQL 16 active.

By the end of this chapter you will have verified:

- Off-loop OWASP Argon2id password hashing on `Eio.Executor_pool.t` with dummy-hash anti-enumeration.
- Database-backed `Session_store` sessions storing only 64-character SHA-256 cookie digests and rotating both session ID and CSRF secrets on privilege changes.
- Single-use SHA-256 password reset tokens (`password_reset_tokens`) with global session revocation.
- Persistent HMAC-SHA256 rate buckets (`auth_rate_buckets`) returning HTTP `429` with `Retry-After`.

## Files touched

- `starter/database/migrations/0005_create_password_resets_and_auth_throttles.{sql,sqlite.sql}`
- `starter/shared/web_paths.{mli,ml}` and `starter/shared/auth_contract.{mli,ml}`
- `starter/app/models/accounts.{mli,ml}`
- `starter/app/http/requests/auth_requests.{mli,ml}`
- `starter/app/http/controllers/auth.{mli,ml}`
- `starter/app/views/auth_html.{mli,ml}`
- `starter/resources/js/pages/Auth/{Login,Register,ForgotPassword,ResetPassword}.vue`

## Step-by-step implementation

### 1. Apply migration `0005` on SQLite 3 and PostgreSQL 16

Migration `0005_create_password_resets_and_auth_throttles.sql` adds `password_reset_tokens` (referencing `users(id) ON DELETE CASCADE` with a 64-character `token_hash` check and indexes on `user_id` and `expires_at`) and `auth_rate_buckets` (indexed on `reset_at`). Its `.sqlite.sql` companion mirrors every constraint and index name so catalog drift stays zero:

```bash
# SQLite 3 (default zero-Docker .env)
dune exec camavel -- migrate --json
dune exec camavel -- migrate:check-drift --json

# PostgreSQL 16 companion verification
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
  dune exec camavel -- migrate --json
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
  dune exec camavel -- migrate:check-drift --json
```

### 2. Hash and verify passwords off the accept fiber

`Camavel.Auth.create` precomputes a startup `dummy_hash` on `env.executor_pool` so unknown-account sign-in attempts perform a full Argon2id verification on a worker domain before returning ``Error `Invalid_credentials``. `Camavel.Auth.register` and `Camavel.Auth.reset_password` always run `Camavel.Auth.Password.hash ~pool:env.executor_pool` before opening a `Camavel_db.Tx.t` transaction.

```ocaml check
let create_starter_auth_service (env : Camavel.Env.t) =
  Camavel.Auth.create ~env ~repo:Starter_app.Models.Accounts.auth_repository
    ~password_cost:Camavel.Auth.Password.owasp_production
    ~throttle_policy:Camavel.Auth.Throttle.default_policy
    ~resolve_client_ip:Camavel_http.Trusted_proxy.client_ip ()
```

### 3. Configure `SESSION_DRIVER=database` and rotate digests on sign-in

Set `SESSION_DRIVER=database` in `.env` (the default). `Camavel_http.Session_store.database` stores only `Session.sha256_token raw_cookie` inside `sessions.id`, enforcing sliding idle expiration (`2` hours standard, `14` days `remember_me`) bounded by non-sliding absolute expiration (`24` hours standard, `30` days `remember_me`).

On registration, login, and password reset, `Camavel.Auth` invokes `Session.regenerate ~rotate_csrf:true session` (and `Session.invalidate session` on logout). `Session_store.Middleware.wrap` drains `Session.drain_retired_token_hashes` and deletes every retired digest in the same transaction that persists the rotated session.

The Vue, React, and Melange sign-in forms retain the email address and clear the password after a rejected sign-in so the user can retry.

### 4. Issue and redeem SHA-256 `Reset_token` links with global revocation

When a user submits `/forgot-password`, `Camavel.Auth.request_password_reset` hashes the raw 256-bit token with `Reset_token.token_hash_sha256`, stores it in `password_reset_tokens`, and returns `Ok None` for unknown emails after a constant-shape dummy step so responses never leak account existence.

When redeeming `/reset-password`, `Camavel.Auth.reset_password` consumes the token atomically via `Reset_token.verify_and_consume_tx`, updates `users.password_hash`, and calls `Session_store.revoke_user_sessions_tx` to revoke all active sessions across other browsers.

```ocaml check
let redeem_reset_and_rotate
    ~(auth : Camavel.Auth.t)
    ~(session : Camavel_http.Session.t)
    ~(client_ip : string)
    ~(raw_token : string)
    ~(password : string)
    ~(password_confirmation : string) =
  Camavel.Auth.reset_password auth ~session ~client_ip ~raw_token ~password
    ~password_confirmation
```

### 5. Guard auth forms with `Throttle` and compare Inertia vs. HTMX routes

`Starter_app.Http.Controllers.Auth` serves both Vue 3 Inertia v3 pages (`/register`, `/login`, `/logout`, `/forgot-password`, `/reset-password`) and zero-PPX `Camavel_html` + HTMX 2 pages (`/html/register`, `/html/login`, `/html/logout`, `/html/forgot-password`, `/html/reset-password`) over the same `Camavel.Auth` service and `Camavel.Auth.Throttle` rules. Exceeding `5` login attempts per account within `300` seconds returns HTTP `429 Too Many Requests` with `Retry-After`.

## Observable checkpoint

1. Run the starter authentication feature suites covering Argon2id offload, session fixation rotation, reset-token consumption, and `429` throttling:

```bash
dune exec camavel -- migrate --json
dune runtest starter/test/feature
```

2. Start `camavel dev`, register an account at `http://127.0.0.1:8000/register`, and inspect the stored 64-character SHA-256 digest in `sessions.id` (confirming it does not equal the raw `camavel_session` browser cookie):

```bash
sqlite3 storage/camavel_dev.sqlite3 "SELECT id, length(id), user_id, expires_at FROM sessions;"
```

3. Submit six wrong passwords for the same email address on `/login` and confirm the sixth response returns HTTP `429` with a positive `Retry-After` header.

## Next chapter and related core concept

Continue to [Chapter 3: Validation, smart types, and Patch](/v0.4/tutorial/03-validation-and-patch), and review the full subsystem reference in [Authentication and sessions](/v0.4/guide/authentication-and-sessions) and [Direct-style Eio, Env.t, and Tx.t](/v0.4/concepts/eio-env-and-tx).
