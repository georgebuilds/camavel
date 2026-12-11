---
title: "Team Publishing Tutorial overview"
description: "Seven-chapter hands-on walkthrough for building and verifying a full-stack multi-user team publishing application with Camavel across migrations 0001 through 0007."
---

# Tutorial: Team Publishing App

This seven-chapter tutorial walks through every layer of Camavel's reference team publishing application, pairing the Inertia v3 + Vue 3 interface with the zero-PPX `Camavel_html` + HTMX companion interface across both zero-Docker SQLite 3 WAL and canonical PostgreSQL 16.

## Prerequisites

Before starting Chapter 1, install the pinned OCaml 5.5, Dune 3.25, Node.js, and native C libraries documented in [Getting started](/v0.2/guide/getting-started) and verify `camavel doctor` exits `0`. Docker is not required: SQLite 3 WAL works locally out of the box, and PostgreSQL 16 runs with identical migrations and queries whenever you set `DATABASE_URL`.

## Seven-chapter progression across migrations `0001..0007`

| Chapter | Migrations | Core modules and subsystems |
| --- | --- | --- |
| [Chapter 1: Setup and migrations](/v0.2/tutorial/01-setup-and-migrations) | `0001..0004` (core tables) and `0005..0007` catalog overview | `camavel new`, dual-dialect SQL migrations, `migrate:check-drift`, `camavel dev`, `camavel tinker`, `route:list` |
| [Chapter 2: Accounts and session auth](/v0.2/tutorial/02-accounts-and-auth) | `0005` (`password_reset_tokens`, `auth_rate_buckets`) | `Camavel.Auth.{Password,Reset_token,Throttle}`, `Eio.Executor_pool.t`, `Camavel_http.Session_store`, `Auth_harness` |
| [Chapter 3: Validation, smart types, and Patch](/v0.2/tutorial/03-validation-and-patch) | `0002`, `0004` (`posts`, `subtitle`, `version`) | `Camavel.Validation.Syntax`, `.mli` smart types, `Form_request`, `savepoint_on_unique_field`, `Patch.t`, `Patch_sql`, `usePatchForm`, `409` conflicts |
| [Chapter 4: Policies and browser security](/v0.2/tutorial/04-policies-and-security) | None (compile-time + runtime guards) | `Route.Auth.{public,authenticated,verified}`, pure `Camavel.Gate`, `Post_policy`, `Attachment_policy`, `Publishing_service`, `Trusted_proxy`, CSRF/CSP, `Error_boundary` |
| [Chapter 5: File uploads and local storage](/v0.2/tutorial/05-uploads-and-storage) | `0006` (`sha256_hex`, `visibility`, `uploaded_by`) | `Camavel_http.{Multipart,Mime_sniff,Content_disposition}`, `Camavel.Storage.{Key,Local,Fake}`, compensating cleanup outside `Tx.t` |
| [Chapter 6: Typed mail and dev capture](/v0.2/tutorial/06-typed-mail-and-capture) | `0007` (`mail_outbox_audit`) | `Camavel.Mail.{Address,Header,Mailable,Capture_driver,Outbox,Dev_inspector}`, `/_dev/mail`, transactional `Mail.queue tx`, `Mail_assertions` |
| [Chapter 7: Testing and verification](/v0.2/tutorial/07-testing-and-verification) | Full `0001..0007` suite | Offline `Alcotest`/`QCheck2`, `Db_harness` (SQLite 3 + PG 16), `Query_counter` N+1 ceilings, compile-fail cram suites, and the 11-command QA pass |

Start with [Chapter 1: Setup and migrations](/v0.2/tutorial/01-setup-and-migrations).
