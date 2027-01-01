---
title: Migrations and schema drift
description: "Plain reviewed SQL migrations with .sqlite.sql companions, SHA-256 checksums, advisory locking, non-transactional DDL recovery, and camavel migrate:check-drift."
---

# Migrations and schema drift

Camavel uses plain, human-reviewed SQL migrations rather than an opaque DDL DSL. Every schema change is visible directly in pull request diffs, protected by SHA-256 checksums, serialized under database locks, and verified against live database catalogs.

## Migration file layout

Migrations live in `database/migrations/` (in the monorepo starter: `starter/database/migrations/`):

- `NNNN_<name>.sql` (or UTC timestamp `YYYYMMDDHHMMSS_<name>.sql`): canonical PostgreSQL SQL.
- `NNNN_<name>.sqlite.sql`: optional SQLite 3 companion override.
- `NNNN_<name>.postgres.sql`: optional explicit PostgreSQL override.

The starter application ships with nine reviewed migrations (`0001` through `0009`):

| Version | Filename | Tables / changes |
| --- | --- | --- |
| `0001` | `0001_create_accounts_and_sessions.sql` | `users`, `sessions`, and session indexes |
| `0002` | `0002_create_posts.sql` | `posts` with `UNIQUE (team_slug, slug)` and optimistic `version` |
| `0003` | `0003_create_jobs.sql` | `jobs` (with partial ready index) and `failed_jobs` |
| `0004` | `0004_add_post_subtitle_and_attachment_ref.sql` | `posts.subtitle` check constraint and `post_attachments` table |
| `0005` | `0005_create_password_resets_and_auth_throttles.sql` | `password_reset_tokens` (SHA-256 hashes) and `auth_rate_buckets` |
| `0006` | `0006_add_attachment_checksum_and_visibility.sql` | `post_attachments.sha256_hex`, `visibility`, `uploaded_by`, and `idx_post_attachments_uploaded_by` |
| `0007` | `0007_create_mail_outbox_audit.sql` | `mail_outbox_audit` transactional outbox audit table and composite indexes |
| `0008` | `0008_create_cache_and_scheduler_locks.sql` | `cache_entries`, `rate_limit_windows`, and `scheduler_leases` for shared SQL caching, distributed rate limiting, and overlap-safe cron scheduling |
| `0009` | `0009_create_personal_access_tokens.sql` | `personal_access_tokens` for [Sanctum API tokens](/v0.4/guide/sanctum-tokens) |

Do not edit an already-applied migration file. Append a new migration instead.

## SHA-256 ledger and locking

`Camavel_migrations` maintains a `schema_migrations` table storing each applied version, name, execution time, transaction mode, state (`applied` or `failed_nontx`), and SHA-256 checksum.

- **Tamper detection:** If a previously applied migration file changes on disk, `camavel migrate` and `camavel migrate:status` refuse to run pending files and exit with code `5` (`Drift_or_query_mismatch`), printing both recorded and current checksums.
- **Serialization:** PostgreSQL runs acquire advisory lock `1819436652` (`pg_advisory_lock`) before inspecting or applying migrations. SQLite runs serialize through `BEGIN IMMEDIATE`.

## Non-transactional DDL and `failed_nontx` recovery

Some PostgreSQL statements such as `CREATE INDEX CONCURRENTLY` cannot execute inside a transaction block. Place the directive on line 1 of the migration file:

```sql
-- camavel: transaction=false
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_posts_title_concurrent
  ON posts (title);
```

If a non-transactional migration fails mid-file, the runner records `state = 'failed_nontx'` in `schema_migrations` and blocks further migrations with exit code `4` until an operator inspects the database and resolves the record explicitly:

```bash
# If the DDL succeeded manually and should stay recorded:
camavel migrate --resolve-failed-nontx 20261206120000 --mark-applied

# If you cleaned up partial objects and want to re-run the migration:
camavel migrate --resolve-failed-nontx 20261206120000 --delete-record
```

## Rebuilding a table on SQLite

SQLite cannot change a column's type or constraints in place, so a migration has to create a new table, copy the rows, drop the old table, and rename the new one. Foreign keys are on while migrations run. Dropping a table that other tables reference therefore deletes its rows first, and every `ON DELETE CASCADE` or `ON DELETE SET NULL` applies: **the child rows are deleted or changed, and the migration still succeeds.** Turning foreign keys off inside the file does not help, because SQLite ignores that pragma inside a transaction.

Start the file with the rebuild directive instead:

```sql
-- camavel: sqlite-rebuild=true
CREATE TABLE users_new (
  id INTEGER PRIMARY KEY,
  email TEXT NOT NULL UNIQUE
);
INSERT INTO users_new (id, email) SELECT id, email FROM users;
DROP TABLE users;
ALTER TABLE users_new RENAME TO users;
```

The runner turns foreign keys off before the transaction, runs `PRAGMA foreign_key_check` before the commit, and turns foreign keys on again afterwards. If any row references a missing parent, the migration rolls back and the error names the affected tables. The check covers the whole database, so violations that existed before the migration also stop it.

- Recreate the table's indexes and triggers in the same file, because dropping the table removes them.
- The directive needs a transaction, so it cannot be combined with `transaction=false`.
- It does not have an effect on PostgreSQL. Put the rebuild in the `.sqlite.sql` companion and use `ALTER TABLE` in the PostgreSQL file.
- Do not add the directive to a migration that has already been applied, because that changes its checksum.

## CLI workflow

```bash
# Scaffold a new UTC-timestamped SQL migration (+ optional SQLite companion)
camavel make:migration add_post_tags --sqlite-override

# Preview statements without executing them
camavel migrate:pretend --dialect postgres
camavel migrate:pretend --only-pending --json

# Apply pending migrations
camavel migrate --json

# Inspect applied, pending, and checksum states
camavel migrate:status --json

# Compare the live database catalog against a fresh migration replay
camavel migrate:check-drift --json
```

`camavel migrate:check-drift` replays your migration files into an isolated reference schema/database, computes canonical structural fingerprints (tables, columns, primary keys, unique constraints, indexes, foreign keys, and check constraints), and compares them against the live database. On any out-of-band DDL edit or dialect parity mismatch, it prints the exact diffs and exits `5`.

HTTP application boot (`bin/main.ml`) does not run migrations implicitly. Always invoke `camavel migrate` explicitly in development scripts and deployment release steps.
