---
title: Direct-style Eio, Env.t, and Tx.t
description: "Why Camavel uses direct-style OCaml 5 Eio fibers, explicit Camavel.Env.t capability records, and opaque single-connection Camavel_db.Tx.t handles."
---

# Direct-style Eio, `Env.t`, and `Tx.t`

Traditional OCaml web stacks wrapped every I/O function in `Lwt.t` or `Async.Deferred.t` promises. Camavel targets OCaml 5.5 and Eio 1.6 exclusively, so handlers read like ordinary sequential OCaml code while running cooperatively inside structured Eio switches.

## Direct-style handlers without monad stacks

Controllers and domain functions do not return monadic wrapper types for I/O. Instead, they accept explicit capabilities (`Camavel.Env.t`, `Camavel_db.Pool.t`, or `Camavel_db.Tx.t`), run Eio operations directly, and return standard `('a, 'err) result` values for expected domain failures.

Because Eio uses structured concurrency (`Eio.Switch.run`), cancelling a parent request fiber (such as a client disconnecting or a request deadline firing) propagates cancellation downward cleanly and runs `Fun.protect` cleanup blocks deterministically.

## Explicit capability records (`Camavel.Env.t`)

`Camavel.Env.t` bundles the capabilities an application needs:

- Eio platform handles (`clock`, `fs`, `net`, `executor_pool`)
- Parsed and redacted `Camavel.Config.t`
- The database connection pool (`Camavel_db.Pool.t`)
- Closure-record services (`Mail.t`, `Storage.t`, `Cache.t`)

Passing `Env.t` explicitly eliminates hidden global singletons, prevents top-level module initialization from opening sockets or databases during `camavel tinker`, and allows `Camavel_test.Env_mock` to substitute deterministic clocks and in-memory fakes in milliseconds.

## Why `Camavel_db.Tx.t` is opaque and single-connection

Database bugs in concurrent servers commonly stem from four mistakes: leaking an uncommitted connection on cancellation, checking out a second pool connection while holding a transaction (pool-exhaustion deadlock), sharing one connection across two fibers, or issuing outbound HTTP calls while holding row locks.

`Camavel_db.Tx.transaction` prevents all four:

1. **One checked-out connection:** `Tx.t` is abstract in `camavel_db.mli` and owns a single connection for the duration of the callback.
2. **Fiber-key nested checkout guard:** Attempting to call `Camavel_db.Tx.transaction` or pool-level queries while already inside a transaction raises `Nested_pool_checkout` immediately rather than deadlocking the pool.
3. **Cancellation-safe rollback and poisoning:** Idle cancellations run `ROLLBACK` inside `Eio.Cancel.protect`; mid-query cancellations poison and close the `libpq` socket immediately so broken protocol state cannot re-enter the pool.
4. **Atomic outbox handoff:** `Camavel_db.Jobs.enqueue tx` writes background jobs on the same `tx` so external side effects happen after commit, never inside open transactions.

```ocaml check
let atomic_status_check (env : Camavel.Env.t) =
  Camavel_db.Tx.transaction env.db (fun tx ->
      let _ = (tx : Camavel_db.Tx.t) in
      Ok (Camavel.Config.App_env.to_string env.config.app_env))
```
