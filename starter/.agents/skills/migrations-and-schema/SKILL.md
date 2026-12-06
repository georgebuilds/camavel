---
name: migrations-and-schema
description: Use when authoring SQL migrations, dialect overrides, non-transactional DDL, or live schema drift checks.
---

# Migrations and Schema

## Reviewed SQL migrations (`Camavel_migrations`)
- Store ordered SQL files under `database/migrations/` named `NNNN_<slug>.sql` (or UTC timestamp prefixes via `camavel make:migration <name>`).
- Add companion `.sqlite.sql` or `.postgres.sql` files whenever a migration needs dialect-specific DDL while preserving structural parity.
- Treat applied migration files as immutable because `Camavel_migrations.Runner` verifies SHA-256 checksums against `schema_migrations` on every run.
- PostgreSQL migrations coordinate concurrency with two-key advisory lock class ID `1819436652l` (`Camavel_migrations.Runner.pg_advisory_lock_class_id`).

## Non-transactional DDL and recovery
- Put `CREATE INDEX CONCURRENTLY` and other non-transactional statements in files whose first line is `-- camavel: transaction=false`.
- Inspect pending, applied, or `failed_nontx` ledger entries with `camavel migrate:status --json` and preview SQL statements with `camavel migrate:pretend --json`.
- Resolve interrupted non-transactional runs explicitly with `camavel migrate --resolve-failed-nontx <version> --mark-applied` or `--delete-record`.

```ocaml
let inspect_migration_files ~migrations_dir =
  let _lock_class : int32 = Camavel_migrations.Runner.pg_advisory_lock_class_id in
  Camavel_migrations.Runner.discover ~dialect:Camavel_db.Dialect.Sqlite
    ~migrations_dir
```

## Drift detection
- Run `camavel migrate:check-drift --json` to compare live SQLite 3 or PostgreSQL 16 catalogs (`columns`, `indexes`, `foreign_keys`, `checks`) against clean replayed migrations.
- Run `camavel migrate` explicitly instead of running DDL automatically during `camavel dev` worker reloads.
