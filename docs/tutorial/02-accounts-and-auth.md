---
title: "Chapter 2: Accounts and session auth"
description: "Pre-1.0 alpha preview of Chapter 2 covering migration 0005, Argon2id hashing on Eio.Executor_pool.t, database sessions with rotation, and auth throttling."
---

# Chapter 2: Accounts and session auth

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for accounts and session authentication and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Building on the `users` and `sessions` tables created in Chapter 1 (`0001_create_accounts_and_sessions.sql`), Chapter 2 wires full account registration, login, logout, password reset, and rate limiting:

1. **Migration `0005_create_password_resets_and_auth_throttles.sql` (+ `.sqlite.sql`):** Adds `password_reset_tokens` (storing SHA-256 token hashes verified in constant time with `Eqaf.equal`) and `auth_rate_buckets` for sliding-window throttling.
2. **Offloaded Argon2id hashing (`Camavel.Auth.Password`):** Runs password hashing and verification inside `Eio.Executor_pool.submit_exn` so CPU-heavy Argon2id operations do not stall Eio HTTP fibers.
3. **Database-backed `Camavel_http.Session_store`:** Persists hashed session IDs in `sessions`, rotates session IDs on login and privilege escalation, and enforces idle and absolute lifetimes.
4. **Starter auth controllers and Vue 3 pages:** Adds `/register`, `/login`, `/logout`, `/forgot-password`, and `/reset-password` backed by access-indexed routes and CSRF protection.

```ocaml
(* Preview: offloading password verification to the configured Eio executor pool *)
let authenticate_credentials env ~email ~password =
  match Models.Accounts.find_user_by_email env.Camavel.Env.db email with
  | None -> Error `Invalid_credentials
  | Some user ->
      if Camavel.Auth.Password.verify ~pool:env.executor_pool
           ~password ~encoded_hash:user.password_hash
      then Ok user
      else Error `Invalid_credentials
```

See also [Authentication and sessions](/guide/authentication-and-sessions) and [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch).
