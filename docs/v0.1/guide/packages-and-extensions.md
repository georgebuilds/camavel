---
title: Packages and extensions
description: "Nine-package MIT workspace architecture, optional isolated S3 overlay in dune-workspace.s3, closure records on Camavel.Env.t, and two-tier license auditing."
---

# Packages and extensions

Camavel splits its framework into nine small, acyclic MIT packages in the default workspace plus an isolated optional overlay for cloud drivers so your default build plan stays fast, permissive, and free of vendor SDK bloat.

## Default nine-package MIT workspace

Root `dune-project` publishes nine coordinated packages under `packages/`:

1. `camavel_shared`: Pure `Stdlib`-only shared contracts, branded IDs, 3-state `Patch.t`, and access-indexed GADT routes compiled under `(modes :standard melange)`.
2. `camavel_db`: Framework-owned Eio database pool, opaque `Tx.t`, `pg_bytecode_shim`, scopes, pagination, `Batch_loader`, transactional `Jobs`, and `db:check`.
3. `camavel_migrations`: Reviewed SQL runner, SHA-256 ledger, advisory locking, non-transactional DDL recovery, and `migrate:check-drift`.
4. `camavel_http`: `cohttp-eio` HTTP/1.1 server, confined streaming `Static` file server (`ETag`/`304`, RFC 9110 `206` byte ranges), outbound `Client` (with deadlines, body caps, `Secret.t` redaction, and `Client.Fake`), FD inheritance, GADT router, sessions, CSRF protection, Stripe-style timestamped webhook signature verification, Yojson codecs, and `Contract_ts` codegen.
5. `camavel_html`: Zero-PPX escaped HTML5 combinators, typed route/form helpers, layout shells, and `Hx.*` HTMX helpers.
6. `camavel_inertia`: Inertia v3 server adapter and Vite 6 manifest/dev resolver.
7. `camavel`: Umbrella runtime (`Config`, `Secret`, `Crypto`, `Auth`, `Validation`, `Env`, `Mail`, `Storage`, `Cache`, `Application`, `Shutdown`, `Dev`, and `argon2_preload`).
8. `camavel_test`: In-process `Test_client`, `Http_client_assertions`, `Env_mock`, SQLite 3 and PostgreSQL 16 `Db_harness`, and `Query_counter`.
9. `camavel_cli`: Unified `camavel` executable (`new`, `doctor`, `dev`, `tinker`, `migrate*`, `db:check`, `route:list`, `contract:generate`, `skills:check`, `make:*`).

Every public library module under `packages/camavel*/` declares an explicit `.mli` interface enforced by `-w +70 -warn-error +70`. See [Package map](/v0.1/reference/packages) for the live module inventory.

## Official optional packages (`camavel_socialite`, `camavel_inertia_melange`)

In addition to the default server packages above, the root workspace publishes opt-in MIT opam packages that are never bundled into core `camavel`:

- `camavel_socialite` (`packages/camavel_socialite/`): Optional OAuth 2.0 Authorization Code + RFC 7636 S256 PKCE client built directly on `Camavel_http.Client` and `Camavel_http.Session` with Google OIDC, GitHub OAuth, and custom provider descriptors. Applications that do not use OAuth do not depend on `camavel_socialite`. See [OAuth 2.0 and OIDC social login](/v0.1/guide/oauth-social-login).
- `camavel_inertia_melange` (`packages/camavel_inertia_melange/`): Optional Melange browser contract interpreter and `@inertiajs/react` v3 bindings for teams compiling OCaml/MLX frontend components.

## Optional driver overlay (`camavel_driver_s3` in `dune-workspace.s3`)

Cloud drivers live outside the default workspace. `drivers/s3/` defines `camavel_driver_s3`, a pure-OCaml AWS SigV4 implementation over `cohttp-eio`, `mirage-crypto`, `digestif`, `ptime`, and `uri` that does not require OpenSSL or `Lwt`.

Build and test the optional S3 overlay in isolation:

```bash
dune build --workspace dune-workspace.s3 @all @runtest
```

## Composing extensions via closure records

`Camavel.Env.t` exposes `Mail.t`, `Storage.t`, and `Cache.t` as plain OCaml record values rather than global registries or typeclasses. To wire a custom storage backend, mailer, or lifecycle hook, pass a record implementation when constructing `Camavel.Env.t` and register startup/teardown handlers on `Camavel.Application`:

```ocaml check
let attach_audit_hook (app : Camavel.Application.t) =
  Camavel.Application.with_resource ~label:"audit_sink"
    ~acquire:(fun ~sw:_ -> ref 0)
    ~release:(fun _counter -> ())
    app
```

## Two-tier MIT license and dependency audit

`scripts/audit-licenses.py` inspects both opam dependency closures and `dune describe external-lib-deps`:

- **Tier 1 (runtime linked closure):** Rejects copyleft runtime libraries without linking exceptions, as well as `dream`, `lwt`, OpenSSL (`ssl`, `eio-ssl`), and `camavel_driver_s3` in the default workspace.
- **Tier 2 (build and dev tools):** Audits build/dev tools such as `melange`, `ocamlformat`, and `utop` explicitly and proves they do not leak into server executables.

```bash
python3 scripts/audit-licenses.py --selftest
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 --dune-dir drivers/s3 --workspace dune-workspace.s3 --json
```
