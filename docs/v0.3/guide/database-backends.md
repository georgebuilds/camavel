---
title: Database backends (SQLite and PostgreSQL)
description: "Zero-Docker SQLite 3 WAL starter profile, canonical PostgreSQL 16 support, production safety guards, and zero-code switching via .env."
---

# Database backends (SQLite and PostgreSQL)

Camavel supports two SQL engines behind the same `Camavel_db` and `Camavel_migrations` APIs:

1. **SQLite 3.35+ (zero-Docker default for local development and tests):** Starts immediately with zero containers or external services. Camavel queries use `RETURNING`, introduced in SQLite 3.35.0; opening a SQLite pool against an older linked `libsqlite3` fails immediately with `Camavel_db.Error.Sqlite_version_too_old`.
2. **PostgreSQL 16 and 19 (CI-tested):** Supports advisory locking, `FOR UPDATE SKIP LOCKED`, `LISTEN`/`NOTIFY`, concurrent indexes, and `camavel db:check` catalog verification. Production Compose defaults to PostgreSQL 16. See the [database upgrade rehearsal](/v0.3/guide/deployment-and-operations#postgresql-16-to-19-backup-and-restore-rehearsal) before changing image majors.

## Mandatory SQLite 3 starter pragmas

Whenever `Camavel_db.Pool` opens a SQLite 3 connection, it executes these pragmas automatically inside `Eio.Cancel.protect`:

```sql
PRAGMA journal_mode = WAL;
PRAGMA foreign_keys = ON;
PRAGMA synchronous = NORMAL;
PRAGMA busy_timeout = 5000;
```

Write transactions in SQLite use `BEGIN IMMEDIATE` so concurrent writers wait cleanly for `busy_timeout` instead of failing mid-transaction with `SQLITE_BUSY` upgrade deadlocks.

## Dialect-aware migrations

Every migration lives under `database/migrations/` as a canonical PostgreSQL SQL file (`NNNN_<name>.sql`). When PostgreSQL DDL uses features SQLite handles differently (such as `UUID`, `TIMESTAMPTZ`, `JSONB`, `BIGSERIAL`, or `btrim`), place a companion `NNNN_<name>.sqlite.sql` file next to it.

`Camavel_migrations.Runner` selects the matching file automatically for the active dialect and checks structural parity across both dialects during `camavel migrate:check-drift`.

## Production fail-closed SQLite guard

Running SQLite in production is often accidental when someone forgets to set `DATABASE_URL`. When `APP_ENV=production`, `Camavel.Config.decode` rejects SQLite URLs by default and exits with code `3`.

If you intentionally deploy a single-node SQLite application, opt in explicitly:

```dotenv
APP_ENV=production
DB_CONNECTION=sqlite
DATABASE_URL=sqlite3:///var/lib/my-app/app.sqlite
CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true
```

## Switching from SQLite to PostgreSQL 16

Switching an existing SQLite application to PostgreSQL 16 does not require editing OCaml source files. Update `.env`:

```dotenv
DB_CONNECTION=postgres
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/my_app
```

Then run your migrations, drift check, and query verification against PostgreSQL 16:

```bash
camavel migrate
camavel migrate:check-drift --json
camavel db:check --json
```

If `DB_CONNECTION` and `DATABASE_URL` disagree (for example `DB_CONNECTION=postgres` paired with a `sqlite3://` URI), `Camavel.Config.decode` rejects the configuration at boot with a `dialect_mismatch` error.
