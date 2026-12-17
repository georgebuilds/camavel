---
title: Packages and extensions
description: "Install and compose the Camavel ecosystem: thirteen official packages, five isolated production drivers, separately released companion libraries, closure records on Camavel.Env.t, and license auditing."
---

# Packages and extensions

Camavel splits its framework into nine core MIT packages, four official add-ons, and five isolated production drivers. Together they form the eighteen MIT packages in the Camavel repository. Companion libraries such as the `wei` Ethereum family are released separately and are not Camavel packages. See [Camavel ecosystem](/v0.3/concepts/ecosystem) for the tier model, naming rules, and membership table.

## Default install and the nine core packages

`camavel new` scaffolds an application against the core packages, and `opam install camavel` is the minimal manual start. Root `dune-project` publishes the nine core packages under `packages/`:

1. `camavel_shared`: Pure `Stdlib`-only shared contracts, branded IDs, 3-state `Patch.t`, and access-indexed GADT routes compiled under `(modes :standard melange)`.
2. `camavel_db`: Framework-owned Eio database pool, opaque `Tx.t`, `pg_bytecode_shim`, scopes, pagination, `Batch_loader`, transactional `Jobs`, and `db:check`.
3. `camavel_migrations`: Reviewed SQL runner, SHA-256 ledger, advisory locking, non-transactional DDL recovery, and `migrate:check-drift`.
4. `camavel_http`: `cohttp-eio` HTTP/1.1 server, confined streaming `Static` file server (`ETag`/`304`, RFC 9110 `206` byte ranges), outbound `Client` (with deadlines, body caps, `Secret.t` redaction, and `Client.Fake`), FD inheritance, GADT router, sessions, CSRF protection, Stripe-style timestamped webhook signature verification, Yojson codecs, and `Contract_ts` codegen.
5. `camavel_html`: Zero-PPX escaped HTML5 combinators, typed route/form helpers, layout shells, and `Hx.*` HTMX helpers.
6. `camavel_inertia`: Inertia v3 server adapter and Vite 6 manifest/dev resolver.
7. `camavel`: Umbrella runtime (`Config`, `Secret`, `Crypto`, `Auth`, `Validation`, `Env`, `Mail`, `Storage`, `Cache`, `Application`, `Shutdown`, `Dev`, and `argon2_preload`).
8. `camavel_test`: In-process `Test_client`, `Http_client_assertions`, `Env_mock`, SQLite 3 and PostgreSQL 16 `Db_harness`, and `Query_counter`.
9. `camavel_cli`: Unified `camavel` executable (`new`, `doctor`, `dev`, `tinker`, `migrate*`, `db:check`, `route:list`, `contract:generate`, `skills:check`, `make:*`).

Every public library module under `packages/camavel*/` declares an explicit `.mli` interface enforced by `-w +70 -warn-error +70`. See [Package map](/v0.3/reference/packages) for the live module inventory.

## Official add-ons (`camavel_socialite`, `camavel_sanctum`, `camavel_facture`, `camavel_inertia_melange`)

The root workspace also publishes four opt-in MIT opam packages. They are official packages, but they are never bundled into core `camavel`:

- `camavel_socialite` (`packages/camavel_socialite/`): Optional OAuth 2.0 Authorization Code + RFC 7636 S256 PKCE client built directly on `Camavel_http.Client` and `Camavel_http.Session` with Google OIDC, GitHub OAuth, and custom provider descriptors. Applications that do not use OAuth do not depend on `camavel_socialite`. See [OAuth 2.0 and OIDC social login](/v0.3/guide/oauth-social-login).
- `camavel_sanctum` (`packages/camavel_sanctum/`): Optional Sanctum-style personal access tokens with hashed 256-bit bearer secrets, strict `Authorization` parsing, registered fail-closed abilities, required expiry, dual-dialect storage, and an audit trail. Applications that do not expose a token API do not depend on `camavel_sanctum`. See [Personal access tokens](/v0.3/guide/sanctum-tokens).
- `camavel_facture` (`packages/camavel_facture/`): Optional first-party Stripe billing add-on (Camavel Facture) providing hosted Checkout reservations, multi-item subscriptions, Billing Portal redirects, hosted invoices, Stripe Tax, Billing Meters, dunning hooks, GDPR unlinking, compile-time entitlement scopes, and the `camavel-facture` CLI. Applications that do not bill customers do not depend on `camavel_facture`. See [Stripe billing (Facture)](/v0.3/guide/facture).
- `camavel_inertia_melange` (`packages/camavel_inertia_melange/`): Optional Melange browser contract interpreter and `@inertiajs/react` v3 bindings for teams compiling OCaml/MLX frontend components. Applications that do not compile a Melange frontend do not depend on it.

Add an add-on explicitly to your application's `dune-project` and `dune` `(libraries ...)` stanza:

```bash
opam install camavel_socialite
opam install camavel_sanctum
opam install camavel_facture
opam install camavel_inertia_melange
```

## Production drivers in isolated overlays

The five production drivers live outside the default workspace under `drivers/`, each with its own `dune-project` and `.opam.locked` file:

| Driver | Capability | Workspace |
| --- | --- | --- |
| `camavel_driver_s3` | AWS SigV4 S3, Cloudflare R2, and MinIO storage | `dune-workspace.s3` or `dune-workspace.drivers` |
| `camavel_driver_smtp` | RFC 5321/5322 SMTP and Postmark/Resend HTTPS mail | `dune-workspace.drivers` |
| `camavel_driver_redis` | RESP3 Redis 7+ and Valkey 8+ cache, sessions, rate limits, pub/sub, and worker wakeup | `dune-workspace.drivers` |
| `camavel_driver_oauth` | OAuth 2.0 PKCE, OIDC discovery, JWKS verification, and account linking | `dune-workspace.drivers` |
| `camavel_driver_tls` | Pure-OCaml TLS 1.2 and TLS 1.3 HTTPS listener and client | `dune-workspace.tls` or `dune-workspace.drivers` |

Build one overlay in isolation or build all five together:

```bash
OCAMLPATH="$PWD/_build/install/default/lib" \
  dune build --profile ci --workspace dune-workspace.s3 --root drivers/s3 @all @install @runtest @check

OCAMLPATH="$PWD/_build/install/default/lib" \
  dune build --profile ci --workspace dune-workspace.drivers --root drivers @all @install @runtest @check
```

None of these drivers enter the default `camavel` dependency closure. Install one only when the deployment needs its capability:

```bash
opam install camavel_driver_s3
opam install camavel_driver_smtp
opam install camavel_driver_redis
opam install camavel_driver_oauth
opam install camavel_driver_tls
```

## Companion libraries outside the Camavel release train

The `wei` family is a set of Ethereum libraries in the separate `georgebuilds/lantern-wei` repository. It is not a Camavel package, not a Camavel dependency, and not shipped inside the Camavel workspace. Today `wei` implements the M1 primitives, while `wei_eio`, `wei_ppx`, and the planned `wei_camavel` overlay are placeholders. Nothing in the family is published on opam yet. Use it only for Ethereum domain work, and follow its own release and support policy. See [Camavel ecosystem](/v0.3/concepts/ecosystem) for the current state and install lines.

## Composing extensions via closure records

`Camavel.Env.t` exposes `Mail.t`, `Storage.t`, and `Cache.t` as plain OCaml record values rather than global registries or typeclasses. To wire a custom storage backend, mailer, or lifecycle hook, pass a record implementation when constructing `Camavel.Env.t` and register startup/teardown handlers on `Camavel.Application`:

```ocaml check
let attach_audit_hook (app : Camavel.Application.t) =
  Camavel.Application.with_resource ~label:"audit_sink"
    ~acquire:(fun ~sw:_ -> ref 0)
    ~release:(fun _counter -> ())
    app
```

## License and dependency audit

`scripts/audit-licenses.py` inspects both opam dependency closures and `dune describe external-lib-deps` across seven modes (`minimum`, `s3-overlay`, `smtp-overlay`, `redis-overlay`, `oauth-overlay`, `tls-overlay`, and `drivers-overlay`):

- **Runtime closure:** Rejects copyleft runtime libraries without linking exceptions, as well as `dream`, `lwt`, OpenSSL (`ssl`, `eio-ssl`), every isolated driver package, `camavel_socialite`, `camavel_sanctum`, and `camavel_facture` in the default plan.
- **Overlay closures:** Verifies each driver independently in both live switch and `.opam.locked` modes, including the pure-OCaml TLS closure, while blocking copyleft drift.
- **Build and dev closure:** Audits build/dev tools such as `melange`, `ocamlformat`, and `utop` explicitly and proves they do not leak into server executables.

```bash
python3 scripts/audit-licenses.py --selftest
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
python3 scripts/audit-licenses.py --mode drivers-overlay --package camavel_driver_s3,camavel_driver_smtp,camavel_driver_redis,camavel_driver_oauth,camavel_driver_tls --dune-dir drivers --workspace dune-workspace.drivers --json
```
