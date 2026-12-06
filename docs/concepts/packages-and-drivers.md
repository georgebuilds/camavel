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

## 2. Isolated optional driver overlays (`dune-workspace.s3` and `dune-workspace.drivers`)

Optional production storage and mail adapters live under `drivers/` in separate directories with their own `dune-project` and lockfiles, excluded from the default build via `(dirs :standard \ drivers)`:

- `drivers/s3/` provides `camavel_driver_s3`, a pure-OCaml AWS SigV4 S3, Cloudflare R2, and MinIO storage driver over `cohttp-eio`, `mirage-crypto`, `digestif`, `eqaf`, `ptime`, and `uri`, wired through `Camavel.Storage.Driver`.
- `drivers/smtp/` provides `camavel_driver_smtp`, an RFC 5321/5322 `STARTTLS` and implicit-TLS SMTP client with MIME dot-stuffing plus a Postmark and Resend HTTPS JSON transactional mail adapter, wired through `Camavel.Mail.Driver`.
- Building the default workspace with `dune build @all` or scaffolding a project with `camavel new` does not compile or link `camavel_driver_s3` or `camavel_driver_smtp`.
- Building the S3 overlay alone uses `OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace dune-workspace.s3 --root drivers/s3 @all @install @runtest @check`.
- Building both production drivers together uses `OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace dune-workspace.drivers --root drivers @all @install @runtest @check`.

## 3. Automated two-tier license verification

`scripts/audit-licenses.py` enforces these boundaries across four audit modes (`minimum`, `s3-overlay`, `smtp-overlay`, and `drivers-overlay`):

- **Tier 1 (runtime closure):** Verifies SPDX license compatibility across every runtime library linked into `camavel_cli` and `starter/bin/main.exe` and rejects forbidden runtime libraries (`lwt`, `dream`, `ssl`, `camavel_driver_s3`, `camavel_driver_smtp`, `colombe`, `mrmime`, `dune-rpc`, and `csexp` inside the server executable) in `minimum` mode.
- **Overlay closures:** Verifies `s3-overlay`, `smtp-overlay`, and `drivers-overlay` independently in both live switch and `.opam.locked` modes while blocking copyleft drift.
- **Tier 2 (dev/build tools):** Audits non-linked tools (`melange`, `menhir`, `ocamlformat`, `utop`, `ocaml-lsp-server`) explicitly so they do not drift silently into production server binaries.
