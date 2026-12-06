---
title: Core concepts overview
description: "Recommended reading order for Camavel's direct-style OCaml 5 and Eio architecture, type-safe boundaries, and single-source contracts."
---

# Core concepts overview

Camavel brings Laravel's full-stack productivity to OCaml 5 by turning recurring web-application bugs into compile-time checks without introducing monad transformer stacks, global mutable registries, or build-time database macros.

## Recommended reading order

1. **[Direct-style Eio, Env.t, and Tx.t](/v0.1/concepts/eio-env-and-tx):** How Camavel uses OCaml 5 effects and explicit capability records instead of `Lwt` or monad stacks, and how `Camavel_db.Tx.t` guarantees single-connection transaction safety.
2. **[Architecture and package layers](/v0.1/concepts/architecture):** The nine-package acyclic workspace graph, dual-mode `camavel.shared`, and why C-stub shims (`pg_bytecode_shim` and `argon2_preload`) exist.
3. **[Routing and dual-mode contracts](/v0.1/concepts/routing-and-contracts):** How access-indexed GADT routes prevent accidental privilege downgrades and unify native OCaml, Melange, and TypeScript URLs.
4. **[Type-safe contracts and Patch](/v0.1/concepts/type-safe-contracts):** Reified `Contract.t` schemas, width-safe numeric types, 3-state `Patch.t`, and deterministic TypeScript generation.
5. **[Models, queries, and db:check](/v0.1/concepts/models-and-queries):** Bounded-context model modules, composable scopes, explicit `Batch_loader`, and PPX-free SQL verification via `libpq`.
6. **[Inertia v3 and Camavel_html parity](/v0.1/concepts/frontend-paths):** Why both Vue 3 + Inertia v3 and zero-PPX `Camavel_html` + HTMX share one domain and validation layer.
7. **[Packages and optional drivers](/v0.1/concepts/packages-and-drivers):** How the default MIT lockfile excludes cloud SDKs, `Dream`, `Lwt`, and OpenSSL while keeping `camavel_driver_s3` isolated.
8. **[Reloads and module boundaries](/v0.1/concepts/reload-and-module-boundaries):** Why explicit `.mli` boundaries, Dune RPC v1, and direct `ocamlrun` bytecode workers keep warm reloads around `610 ms`.
9. **[Laravel to Camavel field guide](/v0.1/concepts/from-laravel-to-ocaml):** Prose walkthrough translating Laravel PHP habits into idiomatic OCaml 5 types and modules.
