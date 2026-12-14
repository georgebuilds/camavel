---
title: Architecture and package layers
description: "Acyclic core package graph, optional official add-ons, dual-mode camavel.shared re-exports, starter layout, and bytecode/linker C-stub shims."
---

# Architecture and package layers

Camavel enforces a strict downward dependency graph across nine core MIT opam packages so low-level libraries remain reusable, fast to rebuild, and compatible with both native OCaml and Melange. Four official add-ons sit at optional leaves of the graph, and five production drivers live entirely outside it.

## Package dependency layers

```text
camavel_shared (Stdlib only; modes: standard + melange)
   ├── camavel_db (Eio, Caqti 3.1, pg_bytecode_shim, Query_registry, Jobs)
   │      └── camavel_migrations (SQL runner, SHA-256 ledger, drift check)
   ├── camavel_http (cohttp-eio, Router, Session, Csrf, Contract_yojson, Contract_ts)
   │      ├── camavel_html (zero-PPX HTML5 + Hx.* HTMX helpers)
   │      ├── camavel_inertia (Inertia v3 wire protocol + Vite resolver)
   │      └── camavel_socialite (optional OAuth 2.0 + S256 PKCE)
   ├── camavel_inertia_melange (optional Melange + React bindings)
   └── camavel (Config, Secret, Validation, Env, Application, Shutdown, Dev, argon2_preload)
          ├── camavel_sanctum (optional bearer tokens, abilities, expiry, audit)
          ├── camavel_facture (optional Stripe billing, subscriptions, portal, CLI)
          ├── camavel_test (Test_client, Env_mock, Db_harness, Query_counter)
          └── camavel_cli (camavel executable, Dev_supervisor, generators, skills:check)
```

The four official add-ons are optional leaves. `camavel_socialite` builds on `camavel_http`, `camavel_sanctum` and `camavel_facture` build on `camavel` and the HTTP/database/migration packages, and `camavel_inertia_melange` builds on `camavel_shared`. None is required by the core `camavel` package.

Five production drivers (`camavel_driver_s3`, `camavel_driver_smtp`, `camavel_driver_redis`, `camavel_driver_oauth`, and `camavel_driver_tls`) live in isolated workspace overlays under `drivers/` and do not enter the default dependency closure. See [Camavel ecosystem](/v0.2/concepts/ecosystem) for the full tier model and [Package isolation and licensing](/v0.2/concepts/packages-and-drivers) for the overlay boundaries.

## Dual-mode `camavel.shared` and `starter/shared/`

`packages/camavel_shared/` compiles with `(modes :standard melange)` and depends only on `Stdlib`. Application code follows the exact same split:

- `starter/shared/` holds branded IDs (`Ids`), routes (`Web_paths`, `Api_paths`), and wire contracts (`Posts_contract`) with zero server-side dependencies.
- `starter/app/` uses `(include_subdirs qualified)` to organize `Domain`, `Models`, `Http.Controllers`, `Http.Requests`, `Policies`, `Jobs`, `Routes`, `Seeders`, and `Views` cleanly without module name collisions.
- `starter/bin/main.ml` wires `Config`, `Application`, `Env`, `Kernel`, and `Http.Server` without performing any top-level I/O during module evaluation.

## Portable C-stub shims included in Camavel

Two small MIT C/loader shims resolve real-world upstream library edge cases automatically for every Camavel app:

1. **`camavel_db.pg_bytecode_shim`:** Upstream `postgresql 5.4.0` defines the 6-argument `PQsendQueryParams_stub_bc` entry point with individual parameters instead of OCaml's bytecode `(value *argv, int argn)` convention. Camavel ships a weak-symbol C shim linked ahead of `postgresql` so async PostgreSQL queries execute cleanly under `ocamlrun` (`camavel dev` and `camavel tinker`) as well as native `ocamlopt` binaries.
2. **`camavel.argon2_preload`:** On Ubuntu 24.04, GNU `ld --as-needed` can drop `libargon2.so.1` because `argon2` resolves symbols dynamically via `ctypes-foreign`. Preloading `libargon2` explicitly keeps Argon2id working identically on macOS and Linux across `.bc` and `.exe` builds.
