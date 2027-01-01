---
title: Troubleshooting
description: "Fixes for macOS Homebrew LIBRARY_PATH, Ubuntu ld --as-needed, PostgreSQL bytecode C-stubs, Unix socket sun_path limits, port conflicts, db:check casts, and migration checksums."
---

# Troubleshooting

Run `camavel doctor --json` first whenever a build, link, or database command fails; it identifies missing headers, mismatched compiler versions, and environment variables automatically.

## macOS linker cannot find `-lpq`, `-lsqlite3`, or `-lffi`

`postgresql 5.4.0` records `-lpq` without an absolute Homebrew `-L` flag, and opam `conf-libffi` checks `brew list libffi`.

Install all native packages and export `LIBRARY_PATH`:

```bash
brew install opam pkgconf libpq sqlite argon2 libffi
export LIBRARY_PATH="/opt/homebrew/opt/libpq/lib:/opt/homebrew/opt/sqlite/lib:/opt/homebrew/opt/libffi/lib:/opt/homebrew/lib"
export PATH="/opt/homebrew/opt/libpq/bin:$PATH"
```

## Ubuntu 24.04 cannot resolve `argon2` symbols at runtime

GNU `ld` on Ubuntu 24.04 defaults to `--as-needed`, which can omit `libargon2.so.1` because `argon2 1.0.2` resolves symbols dynamically via `ctypes-foreign`.

Ensure `libargon2-dev` is installed (`sudo apt-get install -y libargon2-dev`) and call `Camavel.ensure_runtime_shims ()` at application startup so `camavel.argon2_preload` stays linked across both `.bc` and `.exe` builds.

## `ocamlrun` / `camavel tinker` crashes during PostgreSQL queries

Upstream `postgresql 5.4.0` contains a 6-argument bytecode C-stub ABI mismatch on `PQsendQueryParams_stub_bc`. Camavel ships `camavel_db.pg_bytecode_shim` to fix this transparently. If you define a custom executable outside the starter template, call `Camavel.ensure_runtime_shims ()` (or `Camavel_db.ensure_bytecode_shim ()`) in `bin/main.ml` so the shim links ahead of `postgresql`.

## `camavel dev` fails with Unix domain socket path too long (`sun_path`)

POSIX limits Unix domain socket paths (`sun_path`) to 104 bytes on macOS and 108 bytes on Linux. If your project lives inside a deeply nested directory, pass a shorter socket directory:

```bash
camavel dev --socket-dir /tmp/camavel-dev
```

## Port `8000` or Vite port `18350` is already in use

Override the HTTP and Vite ports directly on `camavel dev`:

```bash
camavel dev --port 8080 --vite-port 18351
```

Or run backend-only mode with `camavel dev --no-vite`.

## `camavel db:check` reports parameter OID mismatch on timestamps

PostgreSQL `PQprepare` infers parameter OIDs strictly from SQL context. When passing an RFC 3339 text timestamp to a `TIMESTAMPTZ` column, add an explicit cast in your SQL query:

```sql
UPDATE posts SET published_at = ?::text::timestamptz WHERE id = ?::uuid
```

## `camavel migrate` exits `5` with `checksum_mismatch`

An already-applied SQL file under `database/migrations/` was modified after it was recorded in `schema_migrations`. Revert the edit to the historical file and scaffold a new forward migration with `camavel make:migration <name>` instead.

## `camavel migrate` exits `4` with `blocked_by_failed_nontx`

A previous `-- camavel: transaction=false` migration failed mid-file and recorded `failed_nontx`. Inspect the database, clean up or finish the DDL manually, and run one of the recovery commands printed in the error message:

```bash
camavel migrate --resolve-failed-nontx <version> --delete-record
# or:
camavel migrate --resolve-failed-nontx <version> --mark-applied
```
