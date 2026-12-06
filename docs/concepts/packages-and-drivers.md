---
title: Packages and optional drivers
description: "Why Camavel isolates cloud SDKs outside the default MIT lockfile, audits Tier 1 vs. Tier 2 dependencies, and wires drivers through plain closure records."
---

# Packages and optional drivers

Full-stack web frameworks frequently accumulate heavy transitive dependency trees: OpenSSL bindings, AWS SDK codegen suites, multiple async runtimes, and conflicting licenses. Camavel keeps the default build lean and MIT-compatible through three deliberate constraints.

## 1. Zero cloud SDKs, `Dream`, `Lwt`, or OpenSSL in default runtime

The default workspace (`dune-project` and `camavel.opam.locked`) contains only the nine core `camavel*` packages and `starter/`:

- Concurrency runs strictly on `Eio` (`eio 1.6`). `Lwt` appears only as a `{with-dev-setup}` transitive dependency of `utop` and is strictly forbidden from Tier 1 linked server closures.
- HTTP runs on `cohttp-eio`, never `Dream`.
- Cryptography uses pure-OCaml `mirage-crypto`, `kdf`, `digestif`, `eqaf`, and native `argon2` without OpenSSL (`ssl` / `eio-ssl`). TLS termination is handled at Caddy or nginx by default.

## 2. Isolated optional driver overlays (`dune-workspace.s3`)

Optional cloud adapters live in separate directories with their own `dune-project` and lockfiles:

- `drivers/s3/` provides `camavel_driver_s3`, a pure-OCaml AWS SigV4 implementation over `cohttp-eio`, `mirage-crypto`, `digestif`, `ptime`, and `uri`.
- Building the default workspace with `dune build @all` never compiles or links `camavel_driver_s3`.
- Building the S3 overlay uses `dune build --workspace dune-workspace.s3 @all @runtest` and is audited independently.

## 3. Automated two-tier license verification

`scripts/audit-licenses.py` enforces these boundaries on every pull request in `.github/workflows/ci.yml`:

- **Tier 1 (runtime closure):** Verifies SPDX license compatibility across every runtime library linked into `camavel_cli` and `starter/bin/main.exe` and rejects forbidden runtime libraries (`lwt`, `dream`, `ssl`, `camavel_driver_s3`, `dune-rpc`, `csexp` inside the server executable).
- **Tier 2 (dev/build tools):** Audits non-linked tools (`melange`, `menhir`, `ocamlformat`, `utop`, `ocaml-lsp-server`) explicitly so they never drift silently into production server binaries.
