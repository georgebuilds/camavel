---
title: "Chapter 1: Setup and migrations"
description: "Scaffold a new Camavel application with camavel new, inspect migrations 0001 through 0007 across SQLite 3 WAL and PostgreSQL 16, run migrate:check-drift, and explore routes and tinker."
---

# Chapter 1: Setup and migrations

In this chapter you scaffold a fresh Camavel project, inspect the seven ordered SQL migrations (`0001` through `0007`) and their `.sqlite.sql` companions, apply them cleanly, verify zero schema drift, and inspect the running starter application with `camavel dev`, `camavel route:list`, and `camavel tinker`.

## 1. Scaffold the project

Create a new project defaulting to zero-Docker SQLite 3:

```bash
camavel new ./team-press --db sqlite
cd team-press
```

(When working from a local Camavel repository checkout without global installation, pass `--framework-path /path/to/camavel`.)

To scaffold directly against PostgreSQL 16 instead, run:

```bash
camavel new ./team-press --db postgres
```

`camavel new` generates a fresh 64-hex `APP_KEY` in `.env`, writes `.env.example`, rewrites `starter_shared` and `starter_app` to `team_press_shared` and `team_press_app`, installs the six `.agents/skills/` guides, and formats all OCaml and Dune files automatically so `dune build @all @melange @check @fmt` passes immediately.

## 2. Inspect migrations `0001` through `0007`

Open `database/migrations/` to review the core schema (`0001..0004`) plus the auth, attachment, and mail outbox tables (`0005..0007`) exercised in Chapters 2 through 6:

### `0001_create_accounts_and_sessions.sql`

Creates `users` (`id`, unique `email`, `password_hash`, `email_verified_at`, `created_at`) and `sessions` (`id`, `user_id` FK with `ON DELETE CASCADE`, `csrf_secret`, `payload`, `last_active_at`, `expires_at`) plus `idx_sessions_user_id` and `idx_sessions_expires_at`:

```sql
CREATE TABLE users (
  id                UUID PRIMARY KEY,
  email             TEXT NOT NULL CONSTRAINT users_email_key UNIQUE,
  password_hash     TEXT NOT NULL,
  email_verified_at TIMESTAMPTZ,
  created_at        TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE sessions (
  id             TEXT PRIMARY KEY,
  user_id        UUID REFERENCES users(id) ON DELETE CASCADE,
  csrf_secret    TEXT NOT NULL,
  payload        JSONB NOT NULL DEFAULT '{}'::jsonb,
  last_active_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  expires_at     TIMESTAMPTZ NOT NULL
);
```

Its companion `0001_create_accounts_and_sessions.sqlite.sql` maps `UUID` and `TIMESTAMPTZ` to `TEXT` (with UTC ISO-8601 defaults) and validates `payload` with `CHECK (json_valid(payload))`.

### `0002_create_posts.sql`

Creates `posts` scoped by `team_slug`, enforcing `CONSTRAINT posts_team_slug_key UNIQUE (team_slug, slug)`, `CHECK (status IN ('draft', 'published'))`, and optimistic locking via `version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1)`.

### `0003_create_jobs.sql`

Creates `jobs` (with `BIGSERIAL` / `INTEGER PRIMARY KEY AUTOINCREMENT`, `payload_version`, `attempts`, `max_attempts`, `available_at`, `leased_until`, `leased_by`, and a partial ready index `WHERE leased_until IS NULL`) alongside `failed_jobs`.

### `0004_add_post_subtitle_and_attachment_ref.sql`

Alters `posts` to add nullable `subtitle` (`CHECK (subtitle IS NULL OR (length(btrim(subtitle)) >= 1 AND length(btrim(subtitle)) <= 180))`) and creates `post_attachments` referencing `posts(id) ON DELETE CASCADE` with unique `storage_key` and positive `byte_size`.

### `0005` through `0007` (covered in Chapters 2, 5, and 6)

- `0005_create_password_resets_and_auth_throttles.{sql,sqlite.sql}`: adds `password_reset_tokens` and `auth_rate_buckets` (Chapter 2).
- `0006_add_attachment_checksum_and_visibility.{sql,sqlite.sql}`: adds `sha256_hex`, `visibility`, and `uploaded_by` on `post_attachments` (Chapter 5).
- `0007_create_mail_outbox_audit.{sql,sqlite.sql}`: creates `mail_outbox_audit` for transactional email queuing (Chapter 6).

## 3. Apply migrations and verify drift

Preview the SQL statements, apply all seven migrations, and verify catalog parity:

```bash
camavel migrate:pretend --dialect sqlite
camavel migrate --json
camavel migrate:status --json
camavel migrate:check-drift --json
```

When running against PostgreSQL 16, also run `camavel db:check --json` to prepare every registered Caqti query against the live PostgreSQL catalog.

## 4. Inspect routes, contracts, and the database seeder

List all starter routes (Inertia v3 `/posts`, HTMX `/html/posts`, auth endpoints, attachment endpoints, `/healthz`, and `/api/posts/:post_id`):

```bash
camavel route:list
camavel contract:generate --check --json
```

The starter includes a typed domain layer and model queries that compile cleanly with `ocamlc`:

```ocaml check
let verify_initial_post_title raw =
  match Starter_app.Domain.Posts.Post_title.of_string raw with
  | Ok title -> Ok (Starter_app.Domain.Posts.Post_title.to_string title)
  | Error msg -> Error msg
```

## 5. Run `camavel dev` and `camavel tinker`

Install Node dependencies and start the supervised dev server:

```bash
npm ci
camavel dev
```

In a second terminal, open `camavel tinker` (or run a one-shot `--eval` check) to inspect domain helpers or run a scoped transaction:

```bash
camavel tinker --eval 'Starter_app.Domain.Posts.Post_slug.of_string "hello-camavel"' --json
```

## Next chapter

Continue to [Chapter 2: Accounts and session auth](/v0.1/tutorial/02-accounts-and-auth) to walk through Argon2id password hashing on `Eio.Executor_pool.t`, database-backed `Session_store` rotation, password resets, and auth throttling over migration `0005`.
