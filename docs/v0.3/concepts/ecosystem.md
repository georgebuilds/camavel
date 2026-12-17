---
title: Camavel ecosystem
description: "The four tiers of the Camavel ecosystem: nine core packages, four official add-ons, five isolated production drivers, and separately released companion libraries."
---

# Camavel ecosystem

Camavel is a framework plus a deliberately bounded set of packages around it. The umbrella name is the **Camavel ecosystem**. It has four tiers with different release, dependency, and support boundaries:

- **Core framework packages:** the nine packages that applications build on, from the `camavel` umbrella runtime through `camavel_shared`, `camavel_db`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel_migrations`, `camavel_test`, and `camavel_cli`.
- **Official add-ons:** four opt-in packages that extend the core without entering every application.
- **Production drivers:** five `camavel_driver_*` packages, each with its own Dune project and lockfile, isolated from the default workspace.
- **Companion libraries:** the `wei` family (`wei`, `wei_eio`, `wei_ppx`, and the planned `wei_camavel`), released from a separate repository on a separate release train.

The first two tiers are the **official packages**. Together with the production drivers they form the eighteen MIT packages in the Camavel repository and its release dry-run. Companion libraries are not Camavel packages, are not Camavel dependencies, and are not built by the Camavel workspace.

## Membership and counts

| Scope | Count | Authoritative manifest |
| --- | --- | --- |
| Core framework packages | 9 | root `dune-project` |
| Official add-ons | 4 | root `dune-project` |
| Official packages | 13 | root `dune-project` |
| Production drivers | 5 | `drivers/*/dune-project` |
| Camavel repository and release train | 18 | 13 official packages plus 5 production drivers |
| Companion libraries | 4 defined, 1 implemented | `dune-project` and `overlays/wei_camavel/dune-project` in `georgebuilds/lantern-wei` |

## Package-tier table

Install lines use the public opam package names. If a package is not yet in your configured opam repository, pin the repository at the release tag or install from a checkout as described in [Package isolation and licensing](/v0.3/concepts/packages-and-drivers).

| Tier | Package | Role | Install | Where it lives |
| --- | --- | --- | --- | --- |
| Core | `camavel` | Umbrella runtime: config, secrets, crypto, auth, validation, env, mail, storage, cache, application, shutdown | `opam install camavel` | Default workspace (`packages/camavel/`) |
| Core | `camavel_shared` | Stdlib-only contracts, `Patch.t`, and GADT routes for native OCaml and Melange | `opam install camavel_shared` | Default workspace (`packages/camavel_shared/`) |
| Core | `camavel_db` | Eio pool, `Tx.t`, scopes, pagination, `Batch_loader`, jobs, and `db:check` | `opam install camavel_db` | Default workspace (`packages/camavel_db/`) |
| Core | `camavel_http` | `cohttp-eio` server and client, GADT router, sessions, CSRF, rate limits, uploads, and TypeScript codegen | `opam install camavel_http` | Default workspace (`packages/camavel_http/`) |
| Core | `camavel_html` | Zero-PPX HTML5 and HTMX combinators | `opam install camavel_html` | Default workspace (`packages/camavel_html/`) |
| Core | `camavel_inertia` | Inertia v3 server adapter and Vite manifest resolver | `opam install camavel_inertia` | Default workspace (`packages/camavel_inertia/`) |
| Core | `camavel_migrations` | SQL migration runner, SHA-256 ledger, advisory locking, and drift checks | `opam install camavel_migrations` | Default workspace (`packages/camavel_migrations/`) |
| Core | `camavel_test` | In-process test client, mocks, SQLite and PostgreSQL harnesses, and query counter | `opam install camavel_test` | Default workspace (`packages/camavel_test/`) |
| Core | `camavel_cli` | `camavel` executable: `new`, `doctor`, `dev`, `tinker`, `migrate*`, `db:check`, `route:list`, `contract:generate` | `opam install camavel_cli` | Default workspace (`packages/camavel_cli/`) |
| Official add-on | `camavel_socialite` | OAuth 2.0 with S256 PKCE, Google OIDC and GitHub presets, and custom providers | `opam install camavel_socialite` | Default workspace, opt-in dependency (`packages/camavel_socialite/`) |
| Official add-on | `camavel_sanctum` | Sanctum-style personal access tokens with hashed bearer credentials, registered abilities, required expiry, and an audit trail | `opam install camavel_sanctum` | Default workspace, opt-in dependency (`packages/camavel_sanctum/`) |
| Official add-on | `camavel_facture` | First-party Stripe billing: hosted Checkout, multi-item subscriptions, Billing Portal, invoices, Stripe Tax, Billing Meters, dunning, GDPR privacy, and `camavel-facture` CLI | `opam install camavel_facture` | Default workspace, opt-in dependency (`packages/camavel_facture/`) |
| Official add-on | `camavel_inertia_melange` | Melange Inertia v3 React bindings and `Js.Json.t` contract interpreter | `opam install camavel_inertia_melange` | Default workspace, opt-in dependency (`packages/camavel_inertia_melange/`) |
| Production driver | `camavel_driver_smtp` | STARTTLS and implicit-TLS SMTP, plus Postmark and Resend HTTPS mail | `opam install camavel_driver_smtp` | Isolated overlay (`drivers/smtp/`) |
| Production driver | `camavel_driver_s3` | AWS SigV4, Cloudflare R2, and MinIO object storage | `opam install camavel_driver_s3` | Isolated overlay (`drivers/s3/`) |
| Production driver | `camavel_driver_redis` | RESP3 Redis 7+ and Valkey 8+ cache, sessions, rate limits, pub/sub, and worker wakeup | `opam install camavel_driver_redis` | Isolated overlay (`drivers/redis/`) |
| Production driver | `camavel_driver_oauth` | OAuth 2.0 PKCE, OIDC discovery, JWKS verification, and account linking | `opam install camavel_driver_oauth` | Isolated overlay (`drivers/oauth/`) |
| Production driver | `camavel_driver_tls` | Pure-OCaml TLS 1.2 and TLS 1.3 HTTPS listener and client | `opam install camavel_driver_tls` | Isolated overlay (`drivers/tls/`) |
| Companion | `wei` | Pure Ethereum core. M1 primitives are implemented: Keccak, hex, hashes, EIP-55 addresses, U256/I256, units, RLP, and secp256k1 signatures. ABI, transactions, providers, and bindings are planned. | `opam pin add wei git+https://github.com/georgebuilds/lantern-wei.git` | Separate repository and release train (`georgebuilds/lantern-wei`, `packages/wei/`) |
| Companion | `wei_eio` | Eio JSON-RPC transports and provider. Planning-stage placeholder with no implementation yet. | Not published yet (placeholder) | Separate repository and release train (`packages/wei_eio/`) |
| Companion | `wei_ppx` | Typed contract bindings from ABI JSON or solc artifacts. Planning-stage placeholder with no implementation yet. | Not published yet (placeholder) | Separate repository and release train (`packages/wei_ppx/`) |
| Companion | `wei_camavel` | Optional Camavel integration for Sign-In with Ethereum, event indexing, and contract integration. Planned overlay placeholder. | Not published yet (planned overlay) | Separate repository and release train (`overlays/wei_camavel/`) |

The companion rows are included so the naming and boundary are clear, not to imply that they ship with Camavel. The Camavel workspace does not build them, no official Camavel package depends on them, and they follow their own release schedule. Nothing in the `wei` family is published on opam yet.

## Naming rules

- `camavel` is the umbrella runtime package. It is the package an application normally installs first.
- `camavel_*` is the official namespace for framework subsystems (`_shared`, `_db`, `_http`, and so on). The bare `camavel` package belongs to the same official namespace. All official packages share the Camavel version and release train.
- `camavel_driver_*` is reserved for production drivers. The prefix marks a package that is opt-in, isolated in `drivers/<name>/`, and shipped from its own Dune workspace and lockfile, even though it shares the Camavel repository and release train.
- `wei_*` is the companion library namespace for `georgebuilds/lantern-wei`. `wei` is the base library, `_eio` and `_ppx` name adapters, and `_camavel` names the planned integration overlay. The prefix identifies the library family, not a Camavel package.
- Package names are public API. The ecosystem tiers do not rename existing packages; new packages must fit one of these prefixes and its boundary.

## How to choose a tier

1. **Start with the default install.** `camavel new` scaffolds an application against the core packages, and `opam install camavel` is the minimal manual start. The umbrella depends on the core server packages, so an application does not list every core package by hand.
2. **Add an official add-on only for its feature.** Install `camavel_socialite` when the application needs OAuth 2.0 or OpenID Connect social login. Install `camavel_sanctum` when the application needs bearer personal access tokens for scripts, agents, or native clients. Install `camavel_facture` when the application bills customers through Stripe Checkout, subscriptions, or Billing Portal. Install `camavel_inertia_melange` when it compiles Melange and React frontends. Applications that do not use those features do not depend on them.
3. **Add a production driver only for the deployment capability.** Use `camavel_driver_s3` for object storage, `camavel_driver_smtp` for outbound mail without a local relay, `camavel_driver_redis` for Redis or Valkey backed services, `camavel_driver_oauth` for local JWKS verification and account linking, and `camavel_driver_tls` for proxy-free HTTPS. Build the driver in its overlay workspace and keep the default runtime free of the capability.
4. **Add a companion library only for its domain.** The `wei` family is for Ethereum work. It is not a default dependency, not a framework layer, and not a reason to change a Camavel application that does not need Ethereum primitives.

When in doubt, stay one tier lower. A smaller dependency closure is the default, and every higher tier is an explicit choice.

## License and dependency boundaries

All official packages and production drivers are MIT. The default runtime is deliberately small:

- Concurrency is Eio. HTTP is `cohttp-eio`. Cryptography is pure OCaml (`mirage-crypto`, `kdf`, `digestif`, and `eqaf`) plus native `argon2`, with no OpenSSL.
- The default runtime closure contains no cloud SDK, no `Dream`, and no `Lwt`.
- The five production drivers live under `drivers/` behind `(dirs :standard \ drivers)`, each with its own `dune-project` and `.opam.locked` file, plus its own workspace file where needed. The default build does not compile or link them.
- `scripts/audit-licenses.py` checks the runtime closure and each overlay independently. It rejects copyleft drift, cloud SDKs, `Dream`, `Lwt`, and OpenSSL in the default closure.
- `scripts/verify-opam-release.py` dry-runs all eighteen MIT packages across six release archives before an opam-repository pull request.

The companion family follows the same MIT license but a different boundary. `wei` is pure and does not perform IO or depend on Eio, Lwt, or Camavel. `wei_eio` is planned as the Eio-only transport and provider layer, `wei_ppx` as a build-time binding generator, and `wei_camavel` as the only package that may depend on Camavel. `wei_camavel` is a placeholder today; its `dune-project` does not declare a Camavel dependency until the first overlay implementation. See [Package isolation and licensing](/v0.3/concepts/packages-and-drivers) for the audit modes and build commands.

## Where to go next

- [Package isolation and licensing](/v0.3/concepts/packages-and-drivers): default runtime constraints, driver overlays, and license audits.
- [Packages and extensions](/v0.3/guide/packages-and-extensions): install the official packages, build driver overlays, and compose extensions.
- [Package map](/v0.3/reference/packages): the live workspace inventory generated from `dune-project` and public `.mli` interfaces.
- [Architecture and package layers](/v0.3/concepts/architecture): the dependency graph inside the core.
- [OAuth 2.0 and OIDC social login](/v0.3/guide/oauth-social-login), [Personal access tokens](/v0.3/guide/sanctum-tokens), [Stripe billing (Facture)](/v0.3/guide/facture), [Redis and Valkey driver](/v0.3/guide/redis-and-valkey), [Typed mail and local capture](/v0.3/guide/mail-and-capture), [Uploads and local storage](/v0.3/guide/uploads-and-storage), and [Deployment and operations](/v0.3/guide/deployment-and-operations): tier-specific usage guides.
- [lantern-wei](https://github.com/georgebuilds/lantern-wei): the companion repository and its package boundaries.
