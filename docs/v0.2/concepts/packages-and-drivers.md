---
title: Package isolation and licensing
description: "How Camavel keeps cloud SDKs, Dream, Lwt, and OpenSSL out of the default MIT runtime, isolates five production drivers in their own Dune workspaces, and audits each boundary separately."
---

# Package isolation and licensing

The [Camavel ecosystem](/v0.2/concepts/ecosystem) separates core framework packages, official add-ons, production drivers, and companion libraries. This page explains the dependency and license boundaries that keep those tiers independent.

## 1. Zero cloud SDKs, `Dream`, `Lwt`, or OpenSSL in the default runtime

The root workspace (`dune-project` and `camavel.opam.locked`) contains the thirteen official packages under `packages/`: nine core framework packages and four official add-ons. An application's default dependency set starts from the core packages. The add-ons are opt-in and do not enter the runtime closure unless the application asks for them.

- Concurrency runs strictly on `Eio` (`eio 1.6`). `Lwt` appears only as a `{with-dev-setup}` transitive dependency of `utop` and is strictly forbidden from the linked server closure.
- HTTP runs on `cohttp-eio`, never `Dream`.
- Cryptography uses pure-OCaml `mirage-crypto`, `kdf`, `digestif`, `eqaf`, and native `argon2` without OpenSSL (`ssl` or `eio-ssl`). TLS termination is handled at Caddy or nginx by default.
- `camavel_socialite` adds OAuth 2.0 and OIDC only to applications that depend on it. `camavel_sanctum` adds bearer personal access tokens only to applications that depend on it. `camavel_facture` adds Stripe billing only to applications that depend on it. `camavel_inertia_melange` adds Melange and React bindings only to applications that compile that frontend.

## 2. Isolated production driver overlays

Five optional production adapters live under `drivers/` in separate directories with their own `dune-project` and lockfiles, excluded from the default build via `(dirs :standard \ drivers)`:

- `drivers/s3/` provides `camavel_driver_s3`, a pure-OCaml AWS SigV4 S3, Cloudflare R2, and MinIO storage driver over `cohttp-eio`, `mirage-crypto`, `digestif`, `eqaf`, `ptime`, and `uri`, wired through `Camavel.Storage.Driver`.
- `drivers/smtp/` provides `camavel_driver_smtp`, an RFC 5321/5322 STARTTLS and implicit-TLS SMTP client with MIME dot-stuffing plus a Postmark and Resend HTTPS JSON transactional mail adapter, wired through `Camavel.Mail.Driver`.
- `drivers/redis/` provides `camavel_driver_redis`, a pure-OCaml Eio RESP3 client pool for cache, sessions, sliding-window rate limits, realtime pub/sub, and worker wakeups.
- `drivers/oauth/` provides `camavel_driver_oauth`, a pure-OCaml OAuth 2.0 PKCE and OIDC driver with JWKS signature verification and takeover-safe account linking.
- `drivers/tls/` provides `camavel_driver_tls`, a pure-OCaml OCaml-TLS HTTPS listener and client overlay with SNI, certificate hot-reload, and X.509 preflight checks.

Building the default workspace with `dune build @all` or scaffolding a project with `camavel new` does not compile or link any driver. Each driver keeps its own `.opam.locked` file, and the S3 and TLS overlays also have dedicated workspace files:

- Building the S3 overlay alone uses `OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace dune-workspace.s3 --root drivers/s3 @all @install @runtest @check`.
- Building the TLS overlay alone uses `OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace dune-workspace.tls --root drivers/tls @all @install @runtest @check`.
- Building all five production drivers together uses `OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace dune-workspace.drivers --root drivers @all @install @runtest @check`.

## 3. Automated license verification

`scripts/audit-licenses.py` enforces these boundaries across seven audit modes (`minimum`, `s3-overlay`, `smtp-overlay`, `redis-overlay`, `oauth-overlay`, `tls-overlay`, and `drivers-overlay`):

- **Runtime closure (`minimum`):** Verifies SPDX license compatibility across every runtime library linked into `camavel_cli` and `starter/bin/main.exe` and rejects forbidden runtime libraries (`lwt`, `dream`, `ssl`, `colombe`, `mrmime`, `dune-rpc`, and `csexp` inside the server executable). It also rejects every isolated driver package, `camavel_socialite`, `camavel_sanctum`, and `camavel_facture` from the default plan.
- **Overlay closures:** Verifies `s3-overlay`, `smtp-overlay`, `redis-overlay`, `oauth-overlay`, `tls-overlay`, and `drivers-overlay` independently in both live switch and `.opam.locked` modes while blocking copyleft drift. OpenSSL bindings remain forbidden even in the TLS overlay.
- **Build and dev closure:** Audits non-linked tools (`melange`, `menhir`, `ocamlformat`, `utop`, `ocaml-lsp-server`) explicitly so they do not drift silently into production server binaries.

Run the selftest and the default runtime audit with:

```bash
python3 scripts/audit-licenses.py --selftest
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
```
