---
title: Authentication and sessions
description: "Pre-1.0 alpha preview of Camavel's Argon2id Executor_pool password hashing, database-backed Session_store with rotation, and auth throttling."
---

# Authentication and sessions

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for authentication and sessions and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## Foundations already on `main`

Camavel already ships core session and cryptographic primitives in `packages/camavel_http/` and `packages/camavel/`:

- `Camavel_http.Session` manages authenticated principals (`Principal.t` and `Verified_principal.t`), flash bags, error bags, `HttpOnly` + `SameSite=Lax` + conditional `Secure` cookie serialization, and SHA-256 session-token hashing.
- `Mirage_crypto_rng_unix` supplies OS CSPRNG randomness for session tokens and CSRF secrets.
- `Eqaf.equal` provides constant-time byte comparisons.
- `argon2` and `camavel.argon2_preload` are pinned and linked across macOS and Ubuntu 24.04 (`ld --as-needed` safe).
- Migration `0001_create_accounts_and_sessions.sql` creates the `users` and `sessions` tables on both PostgreSQL 16 and SQLite 3.

## Upcoming alpha interfaces

The full authentication module expands these foundations with:

- **`Camavel.Auth.Password` on `Eio.Executor_pool.t`:** Runs CPU-bound Argon2id hashing and verification on dedicated worker domains via `Eio.Executor_pool.submit_exn` so password verification does not block Eio event-loop fibers.
- **Database-backed `Camavel_http.Session_store`:** Persists SHA-256 hashed session identifiers in `sessions`, rotates session IDs on login and privilege changes, and enforces idle and absolute expiration windows.
- **Password resets and throttling (migration `0005`):** Adds `password_reset_tokens` (storing SHA-256 token digests verified with `Eqaf.equal`) and `auth_rate_buckets` for database-backed login and reset throttling.
- **Starter auth flows:** Interactive `/register`, `/login`, `/logout`, `/forgot-password`, and `/reset-password` controllers and Vue 3 pages.

```ocaml
(* Preview signature for Argon2id verification offloaded to Eio.Executor_pool *)
val verify_password :
  executor_pool:Eio.Executor_pool.t ->
  password:string ->
  encoded_hash:string ->
  bool
```

Track progress on [Roadmap and status](/reference/roadmap) and [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth).
