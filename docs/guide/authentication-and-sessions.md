---
title: Authentication and sessions
description: "Camavel's Argon2id Executor_pool password hashing, database-backed Session_store with fixation rotation, password reset tokens, and persistent auth throttling."
---

# Authentication and sessions

Camavel ships an account and session security layer built around multicore OCaml 5 domains, database-backed session storage, hashed bearer tokens, and persistent rate throttling.

## Multicore Argon2id password hashing

`Camavel.Auth.Password` hashes passwords with OWASP Argon2id v1.3 defaults (`m=19456` KiB, `t=2`, `p=1`, 16-byte CSPRNG salts from `Mirage_crypto_rng`, 32-byte derived tags) and verifies derived tags in constant time with `Eqaf.equal`.

Every hashing and verification entry point requires `pool:Eio.Executor_pool.t` and dispatches C-FFI execution via `Eio.Executor_pool.submit_exn ~weight:1.0`, so CPU-intensive password hashing does not block Eio event-loop fibers or hold pooled database connections.

```ocaml
(* Camavel.Auth.Password offloads OWASP Argon2id strictly to Eio.Executor_pool.t *)
let verify_account_password ~pool ~dummy_hash ~stored_hash plaintext =
  Camavel.Auth.Password.verify_user_or_dummy
    ~pool
    ~dummy_hash
    ~stored_hash
    plaintext
```

Key invariants:

- `Password.validate_plain` enforces 12 to 128 UTF-8 bytes without truncating spaces or Unicode characters and rejects null bytes.
- `Password.verify_user_or_dummy` executes a full `Executor_pool` Argon2id verification against a startup-generated `dummy_hash` when an account does not exist, keeping unknown-account timing aligned with registered accounts.
- `Password.needs_rehash` detects outdated cost parameters so `Camavel.Auth.login` upgrades legacy hashes transparently on sign-in.
- `camavel.argon2_preload` guards Linux `--as-needed` linkers so `libargon2` stays linked across macOS and Ubuntu 24.04.

## Database sessions and fixation rotation

`Camavel_http.Session_store` supports `database` (default), `cookie` (ChaCha20-Poly1305 AEAD), and `memory` drivers selected via `SESSION_DRIVER`.

With `SESSION_DRIVER=database`:

- The browser cookie holds a 64-character CSPRNG hex token, while `sessions.id` stores only its 64-character SHA-256 hex digest.
- `Session_store.database` enforces sliding idle expiration (`SESSION_IDLE_TTL_SECONDS`, default 2 hours; 14 days for `remember_me`) and non-sliding absolute expiration (`SESSION_ABSOLUTE_TTL_SECONDS`, default 24 hours; `SESSION_REMEMBER_TTL_SECONDS`, default 30 days).
- Registration, sign-in, password reset, and sign-out rotate both the session ID and the CSRF secret (`Session.regenerate ~rotate_csrf:true` or `Session.invalidate`), atomically deleting superseded `sessions.id` digests.
- `Session_store.revoke_user_sessions` deletes all active sessions for a user on password reset, and `Session_store.prune_expired` removes expired rows.

## Password resets and persistent throttling

Migration `0005_create_password_resets_and_auth_throttles.sql` (plus its `.sqlite.sql` companion) adds `password_reset_tokens` and `auth_rate_buckets`:

- **`Camavel.Auth.Reset_token`:** Issues 256-bit base64url tokens stored only as SHA-256 digests (`token_hash`), compares digests with `Eqaf.equal`, enforces single-use atomic `consumed_at` updates, and revokes all user sessions on reset.
- **`Camavel.Auth.Throttle`:** Persists HMAC-SHA256-keyed per-IP and per-account rate buckets in `auth_rate_buckets`, returns HTTP `429 Too Many Requests` with `Retry-After` headers when exceeded, and clears account login buckets on valid sign-in.

## Starter authentication routes

The starter application ships both Vue 3 Inertia v3 pages (`/register`, `/login`, `/logout`, `/forgot-password`, `/reset-password`) and HTMX 2 server-HTML companions (`/html/register`, `/html/login`, `/html/logout`, `/html/forgot-password`, `/html/reset-password`). Unauthenticated requests to `/api/*` receive HTTP `401` JSON (`{"error":"unauthenticated"}`).

For fast feature tests, `Camavel_test.Auth_harness` provides `fast_password_cost`, `acting_as`, and `extract_reset_token_from_mail`.

See [Environment variables](/reference/configuration) and [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth) for configuration and walkthrough details.
