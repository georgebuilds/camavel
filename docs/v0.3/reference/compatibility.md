---
title: Compatibility and upgrade policy
description: "Tested OCaml, Dune, Melange, Eio, Caqti, PostgreSQL, SQLite, Node, and OS matrix, native C library floors, lockstep compiler policy, and pre-1.0 SemVer .mli guarantees for Camavel."
---

<script setup lang="ts">
import snapshotData from '../snapshot-data.json'
const pins = snapshotData.pins
const workspace = snapshotData.workspace
</script>

# Compatibility and upgrade policy

Camavel pins and tests a single co-installable OCaml 5, Dune, Melange, database, and Node.js toolchain across macOS and Linux. Every version in the table below is read at build time from `dune-project`, `camavel.opam.locked`, `drivers/s3/camavel_driver_s3.opam.locked`, `drivers/smtp/camavel_driver_smtp.opam.locked`, `.ocamlformat`, `starter/package.json`, and `.github/workflows/ci.yml`.

## Tested toolchain support matrix

| Component | Pinned CI / lock version | Declared opam / CLI bound | Support tier and authoritative source |
| --- | --- | --- | --- |
| Framework release | `{{ pins.releaseVersion }}` (tag `{{ pins.releaseTag }}`) | `= version` (internal) / `>= 0.3.0 & < 0.4.0` (apps) | Tier 1 (CI) · `dune-project`, `drivers/*/dune-project`, `CHANGELOG.md` |
| OCaml compiler | `{{ pins.ocaml }}` (`ocaml-base-compiler`) | `>= 5.5.0` (`>= 5.5.0 & < 5.6.0` on `camavel_inertia_melange`) | Tier 1 (CI) · `camavel.opam.locked`, `.github/workflows/ci.yml`, `Dockerfile` |
| Dune & `dune-rpc` | `{{ pins.dune }}` (`(lang dune {{ pins.duneLang }})`) | `>= 3.25` (`camavel doctor`: `3.25.x`) | Tier 1 (CI) · `dune-project`, `camavel.opam.locked` |
| Melange & React | `melange {{ pins.melange }}`, `reason-react {{ pins.reasonReact }}` | `>= 7.0.1-55`, `>= 0.17.0` (`depopts: ["melange"]` on `camavel_shared` and `camavel`) | Tier 1 (CI) · `camavel_inertia_melange.opam`, `camavel.opam.locked` |
| Eio runtime | `eio {{ pins.eio }}`, `eio_main {{ pins.eio }}` | `>= 1.6` | Tier 1 (CI) · Governance Policy 5 lower-bound constraint (co-installable with `eio 1.6` and `1.7+`) |
| Caqti & DB C bindings | `caqti {{ pins.caqti }}`, `sqlite3 {{ pins.sqliteLocked }}` | `caqti >= 3.1.0`, `postgresql >= 5.4.0`, `sqlite3 >= 5.2.0` | Tier 1 (CI) · Paired with `camavel_db.pg_bytecode_shim` |
| HTTP & crypto | `cohttp-eio {{ pins.cohttpEio }}`, `multipart_form 0.8.0`, `multipart_form-eio 0.8.0`, `argon2 1.0.2`, `mirage-crypto 2.4.1`, `eqaf 0.10` | `cohttp-eio >= 6.3.0`, `multipart_form >= 0.8.0`, `multipart_form-eio >= 0.8.0`, `argon2 >= 1.0.2`, `mirage-crypto >= 2.0.0`, `mirage-crypto-rng >= 2.0.0`, `ctypes >= 0.24.0` | Tier 1 (CI) · Paired with `camavel.argon2_preload` on Linux and BSD |
| Editor, formatter & docs | `ocaml-lsp-server {{ pins.ocamlLsp }}`, `ocamlformat {{ pins.ocamlformat }}`, `utop {{ pins.utop }}`, `odoc` | `odoc >= 3.0.0` (editor tools pinned in `camavel.opam.locked`, omitted from published `.opam` files) | Tier 1 (Dev / Docs) · `.ocamlformat`, `camavel.opam.locked` |
| Database engines | PostgreSQL `{{ pins.postgres }}`, SQLite `{{ pins.sqliteEngineMin }}+` | PostgreSQL `>= 16.0`, SQLite `>= 3.35.0` | Tier 1 (CI) · PostgreSQL `{{ pins.postgres }}` canonical; SQLite `{{ pins.sqliteEngineMin }}+` required for `UPDATE ... RETURNING` |
| Node.js & frontends | Node `{{ pins.node }}` LTS, `@inertiajs/vue3 {{ pins.inertiaVue }}` (`{{ pins.inertia }}`), `@inertiajs/react 3.x` | Node `>= 22.0.0` | Tier 1 (CI) · `starter/package-lock.json`, `starter-melange/package-lock.json` |
| Switch lockfiles | `{{ pins.defaultLockedCount }}` default, `{{ pins.s3LockedCount }}` S3, `{{ pins.smtpLockedCount }}` SMTP, `{{ pins.redisLockedCount }}` Redis, `{{ pins.oauthLockedCount }}` OAuth, `{{ pins.tlsLockedCount }}` TLS | Exact 6-way shared version parity (`0` mismatches) | Tier 1 (CI) · Verified by `scripts/check-opam-matrix.py` |

## Platform support tiers

### Tier 1 (CI-gated)

Every pull request and `main` build executes the full OCaml, Melange, contract, frontend, driver overlay, and opam matrix verification pipeline on:

- **Ubuntu `24.04` (`x86_64`)**: default workspace build, tests, PostgreSQL `{{ pins.postgres }}` integration, all five isolated production driver overlays, VitePress docs, and `scripts/check-opam-matrix.py`.
- **macOS `15` (`arm64`)**: default workspace build, Melange dual-mode compilation, license audit, and `scripts/check-opam-matrix.py`.
- **`debian:bookworm-slim` containers**: stripped native `ocamlopt` production runtime image built by the repository `Dockerfile` and verified under non-root UID `10001`.

### Tier 2 (Community-supported)

- **Linux `arm64`** (`Ubuntu 24.04`, `Debian 12+`, and recent Fedora releases) with matching system C headers and `opam 2.x`.
- **PostgreSQL `17+`** when schema and client protocol remain backward-compatible with PostgreSQL `{{ pins.postgres }}`.

### Unsupported configurations

- **OCaml `< 5.5.0` or unverified `>= 5.6.0`** before the lockstep Melange, `ppxlib`, `ocaml-lsp-server`, `ocamlformat`, `eio`, and `caqti-eio` alignment completes.
- **Floating unlocked switches** without a checked-in `.opam.locked` file for reproducible builds.
- **Native Windows outside WSL2** (use WSL2 with Ubuntu `24.04` for Tier 1 parity). All eighteen published `.opam` manifests declare `available: os != "win32"`.
- **SQLite `< 3.35.0`**: atomic job claims, outbox updates, and other queries depend on `RETURNING`, introduced in SQLite `3.35.0`. Opening a SQLite pool on an older linked `libsqlite3` fails immediately with `Camavel_db.Error.Sqlite_version_too_old`.
- **SQLite in production without explicit opt-in**: `APP_ENV=production` fails closed on SQLite unless `ALLOW_SQLITE_IN_PRODUCTION=true` is set intentionally.

## Native C library and linker requirements

Camavel binds directly to native C libraries for PostgreSQL (`libpq`), SQLite (`libsqlite3`), Argon2id (`libargon2`), and foreign calls (`libffi`), without requiring OpenSSL in the default runtime closure.

### macOS (Homebrew)

```bash
brew install pkgconf libpq sqlite argon2 libffi
```

Because Homebrew installs keg-only `libpq`, `sqlite`, and `libffi` under `/opt/homebrew/opt/...`, the `camavel` CLI automatically resolves `LIBRARY_PATH`, `PKG_CONFIG_PATH`, and `PATH` for child builds and exposes the detected paths in `camavel doctor --json`.

### Ubuntu 24.04 / Debian 12 build dependencies

```bash
sudo apt-get update
sudo apt-get install -y --no-install-recommends \
  bubblewrap pkg-config libgmp-dev libpq-dev postgresql-client \
  libsqlite3-dev sqlite3 libargon2-dev libffi-dev
```

### Debian runtime container packages (`debian:bookworm-slim`)

Production runtime images install only the shared runtime libraries (zero compilers or header packages):

```bash
apt-get install -y --no-install-recommends \
  ca-certificates libpq5 libargon2-1 libsqlite3-0 libffi8
```

### Why `camavel_db.pg_bytecode_shim` and `camavel.argon2_preload` exist

- **`camavel_db.pg_bytecode_shim`**: Upstream `postgresql <= 5.4.0` omits the 6-argument bytecode wrapper `PQsendQueryParams_stub_bc(value *argv, int argn)` needed by `ocamlrun` during `camavel dev` bytecode reloads and bytecode test runs. Listing `camavel_db.pg_bytecode_shim` first in `(libraries ...)` supplies the wrapper cleanly until an upstream fix ships.
- **`camavel.argon2_preload`**: Linux linkers with `--as-needed` can drop `libargon2.so` from native executables when Argon2id is invoked through `ctypes-foreign`. Linking `camavel.argon2_preload` keeps `libargon2` resident across both macOS and Linux.

## Lockstep OCaml and Melange compiler-upgrade policy

Camavel compiles `camavel_shared` and `starter/shared/` under `(modes :standard melange)` and `camavel_inertia_melange` under `(modes melange)` in the same developer switch as native `eio` and `caqti-eio` server code. Because Melange ships compiler-minor-coupled releases (such as `melange {{ pins.melange }}` for OCaml `5.5.x`) and shares OCaml AST internals with `ppxlib`, `ocaml-lsp-server`, and `ocamlformat`, Camavel does not leave `ocaml` unbounded.

Published server packages declare `"ocaml" {>= "5.5.0"}` without speculative upper bounds in compliance with `ocaml/opam-repository` Governance Policy 5, while `camavel_inertia_melange` declares `"ocaml" {>= "5.5.0" & < "5.6.0"}` to match upstream `melange`. Camavel advances its CI and lockfile compiler pin to a new OCaml minor series (for example `5.6.x`) in a single atomic pull request only when all six anchor packages co-resolve cleanly on both macOS `arm64` and Linux `x86_64`:

1. Compiler-suffixed `melange` release matching the target OCaml minor version (for example `*-56`).
2. `ppxlib` supporting the new OCaml AST parsetree.
3. `ocaml-lsp-server` matching the target compiler.
4. `ocamlformat` updated in lockstep with `.ocamlformat`.
5. `eio` and `eio_main` within the tested direct-style runtime range.
6. `caqti` and `caqti-eio` compatible with the target `eio` release.

### Why `.opam.locked` is primary over `dune pkg lock`

Camavel uses opam lockfiles (`camavel.opam.locked`, `drivers/s3/camavel_driver_s3.opam.locked`, `drivers/smtp/camavel_driver_smtp.opam.locked`, `drivers/redis/camavel_driver_redis.opam.locked`, `drivers/oauth/camavel_driver_oauth.opam.locked`, and `drivers/tls/camavel_driver_tls.opam.locked`) as the authoritative switch lock mechanism because `dune pkg lock` omits `:with-dev-setup` packages including `melange`, `utop`, and `ocaml-lsp-server`. `dune pkg lock` remains experimental until it handles dual-mode Melange and dev-setup toolchains cleanly.

## Pre-1.0 SemVer and `.mli` stability guarantees

Every library compilation unit across all {{ workspace.packages.length }} packages compiles under `-w +70 -warn-error +70` (every `.ml` module requires an explicit `.mli` file). Normalized public `.mli` declarations and digests are recorded in `docs/reference/opam-manifest.json` (`schemaVersion: 1`) and verified on every pull request by `scripts/check-opam-matrix.py --only api-surface`.

| Change category | Pre-1.0 SemVer bump | Policy |
| --- | --- | --- |
| Bug fixes, security patches, internal refactors that do not change public `.mli` signatures | Patch (`0.1.0` to `0.1.1`) | Safe drop-in upgrade inside `>= 0.1.0 & < 0.2.0`; `opam-manifest.json` does not lose declarations. |
| Additive `.mli` functions, optional parameters, or new modules | Patch or minor (`0.1.x` / `0.2.0` / `0.3.0`) | Recorded in `CHANGELOG.md` and refreshed via `python3 scripts/check-opam-matrix.py --write-baseline`. |
| Breaking `.mli` signature changes, removed functions, or OCaml/Eio/Caqti minor bumps | Minor (`0.1.x` to `0.2.0`, `0.2.x` to `0.3.0`) | Documented with migration steps in `CHANGELOG.md` and [Upgrading and dependency pins](/v0.3/guide/upgrading). |
| Internal linker shims (`Camavel_db.Pg_bytecode_shim`, `Camavel.Argon2_preload`) | Internal implementation detail | Linked automatically by `camavel_db` and `camavel`; application code should not call shim internals directly. |

### Optional driver workspace isolation

The thirteen official packages live in root `dune-project` and do not link cloud SDKs, SMTP clients, OpenSSL, Dream, or Lwt. Five production drivers live behind isolated Dune workspaces:

- `drivers/s3/camavel_driver_s3.opam` (`dune-workspace.s3` and `dune-workspace.drivers`): pure-OCaml AWS SigV4 S3, Cloudflare R2, and MinIO storage driver.
- `drivers/smtp/camavel_driver_smtp.opam` (`dune-workspace.drivers`): isolated RFC 5321/5322 SMTP and Postmark/Resend HTTPS mail driver.
- `drivers/redis/camavel_driver_redis.opam` (`dune-workspace.drivers`): pure-OCaml RESP3 Redis 7+ and Valkey 8+ cache, session, rate-limit, pub/sub, and worker wakeup driver.
- `drivers/oauth/camavel_driver_oauth.opam` (`dune-workspace.drivers`): pure-OCaml OAuth 2.0 PKCE, OIDC, JWKS verification, and account-linking driver.
- `drivers/tls/camavel_driver_tls.opam` (`dune-workspace.tls` and `dune-workspace.drivers`): pure-OCaml TLS 1.2 and TLS 1.3 HTTPS listener and client driver.

### Automated matrix verification

Run the full packaging and compatibility gate locally:

```bash
python3 scripts/check-opam-matrix.py --selftest
python3 scripts/check-opam-matrix.py --json
```

`scripts/check-opam-matrix.py` enforces eight checks: deterministic `dune-project` to `.opam` sync, `opam lint --strict --warnings=@1..99` with unified metadata, Governance Policy 5 lower bounds with `{= version}` sibling lockstep constraints and Dune library completeness, six-way `.opam.locked` interval satisfaction and zero shared-package skew, acyclic 18-package DAG with Melange isolation and zero server PPX, `.mli` API surface parity against `docs/reference/opam-manifest.json`, ephemeral annotated-tag `dune subst` watermark substitution, and read-only `OPAMREADONLY=1 opam install --deps-only --dry-run` solver verification across core and all five driver overlays.

### Pre-tag versus post-tag `camavel new` workflows

`camavel new` scaffolds `(generate_opam_files true)`, bounded `>= 0.3.0 & < 0.4.0` framework dependencies, and an `opam lint`-clean `<app>.opam` manifest in both default Vue 3 and `--melange` modes:

- **Before opam-repository publication (local monorepo development):** Pass `--framework-path /path/to/camavel` so `camavel new` symlinks `vendor/camavel` and builds directly against the local checkout.
- **After cutting an annotated Git release tag (`{{ pins.releaseTag }}`) or opam-repository release:** Omit `--framework-path` and install the framework packages from opam or a Git tag pin:

```bash
opam pin add https://github.com/georgebuilds/camavel.git#{{ pins.releaseTag }} --no-action
opam install . --deps-only --with-test --yes
```

See [Upgrading and dependency pins](/v0.3/guide/upgrading) for application upgrade checklists, lockfile refresh commands, and maintainer release steps.
