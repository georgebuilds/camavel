---
name: migrations-and-schema
description: Use when authoring SQL migrations (0001..0007+), dialect overrides, PostgreSQL backfill defaults vs. SQLite table rebuilds, non-transactional DDL, or schema drift checks.
---

# Migrations and Schema

## Starter migration catalog (`0001..0007`)
- `0001_create_accounts_and_sessions.{sql,sqlite.sql}`: `users` and `sessions` (`sessions.id` stores 64-hex SHA-256 cookie digests).
- `0002_create_posts.{sql,sqlite.sql}`: `posts` with `(team_slug, slug)` uniqueness and optimistic `version` column.
- `0003_create_jobs.{sql,sqlite.sql}`: `jobs` and `failed_jobs` transactional queue tables.
- `0004_add_post_subtitle_and_attachment_ref.{sql,sqlite.sql}`: nullable `posts.subtitle` and `post_attachments`.
- `0005_create_password_resets_and_auth_throttles.{sql,sqlite.sql}`: `password_reset_tokens` (SHA-256 `token_hash`, `consumed_at`) and `auth_rate_buckets` (HMAC-SHA256 `bucket_key`).
- `0006_add_attachment_checksum_and_visibility.{sql,sqlite.sql}`: adds `sha256_hex`, `visibility` (`'private' | 'team'`), and `uploaded_by` FK on `post_attachments`.
- `0007_create_mail_outbox_audit.{sql,sqlite.sql}`: `mail_outbox_audit` linking queued `jobs` to idempotent mailable delivery status.

## Dialect parity patterns (`Camavel_migrations`)
- Store ordered SQL files under `database/migrations/` named `NNNN_<slug>.sql` (or UTC timestamp prefixes via `camavel make:migration <name>`), paired with `.sqlite.sql` when PostgreSQL syntax differs.
- Treat applied migration files as immutable because `Camavel_migrations.Runner` verifies SHA-256 checksums against `schema_migrations` on every run.
- When backfilling a `NOT NULL` column without a permanent default (as in `0006`), add the column with a temporary `DEFAULT`, backfill rows, and drop the default via `ALTER TABLE ... ALTER COLUMN ... DROP DEFAULT` on PostgreSQL; use a transactional table rebuild (`CREATE TABLE ..._new`, `INSERT INTO`, `DROP TABLE`, `ALTER TABLE ... RENAME TO`) in the `.sqlite.sql` companion so both catalogs match with zero lingering defaults.
- PostgreSQL migrations coordinate concurrency with two-key advisory lock class ID `1819436652l` (`Camavel_migrations.Runner.pg_advisory_lock_class_id`).

## Non-transactional DDL and recovery
- Put `CREATE INDEX CONCURRENTLY` and other non-transactional statements in files whose first line is `-- camavel: transaction=false`.
- Inspect pending, applied, or `failed_nontx` ledger entries with `camavel migrate:status --json` and preview SQL statements with `camavel migrate:pretend --json`.
- Resolve interrupted non-transactional runs explicitly with `camavel migrate --resolve-failed-nontx <version> --mark-applied` or `--delete-record`.

```ocaml
let inspect_migration_files ~migrations_dir =
  let _lock_class : int32 = Camavel_migrations.Runner.pg_advisory_lock_class_id in
  let pg_files =
    Camavel_migrations.Runner.discover ~dialect:Camavel_db.Dialect.Postgres
      ~migrations_dir
  in
  let sqlite_files =
    Camavel_migrations.Runner.discover ~dialect:Camavel_db.Dialect.Sqlite
      ~migrations_dir
  in
  (pg_files, sqlite_files)
```

## Drift detection
- Run `camavel migrate:check-drift --json` on both SQLite 3 and PostgreSQL 16 to verify identical `columns`, `indexes`, `foreign_keys`, and `checks`.
- Run `camavel migrate` explicitly instead of running DDL automatically during `camavel dev` worker reloads.
