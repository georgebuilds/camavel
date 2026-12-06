---
title: "Team Publishing Tutorial overview"
description: "Seven-chapter roadmap for building a full-stack multi-user team publishing application with Camavel, from zero-Docker SQLite and PostgreSQL 16 setup through verification."
---

# Tutorial: Team Publishing App

This seven-chapter tutorial walks through the design and verification of Camavel's reference team publishing application, covering both the Inertia v3 + Vue 3 interface and the zero-PPX `Camavel_html` + HTMX companion interface.

## Prerequisites

Before starting Chapter 1, install the pinned OCaml 5.5, Dune 3.25, Node.js, and native C libraries documented in [Getting started](/guide/getting-started) and verify `camavel doctor` exits `0`. Docker is not required for Chapter 1; SQLite 3 WAL mode works locally out of the box, and PostgreSQL 16 can be enabled at any time.

## Chapter roadmap

| Chapter | Focus | Availability |
| --- | --- | --- |
| [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations) | `camavel new`, SQL migrations `0001` through `0004` (SQLite 3 + PostgreSQL 16), `migrate:check-drift`, `dev`, `tinker`, and `route:list` | Shipping on `main` |
| [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth) | Migration `0005`, Argon2id on `Eio.Executor_pool.t`, database `Session_store`, session rotation, and auth throttling | Alpha workspace preview |
| [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch) | Applicative `Camavel.Validation`, `.mli`-abstract smart types, unique-constraint mapping, 3-state `Patch.t`, and `409` optimistic locking | Alpha workspace preview |
| [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security) | Access-indexed route guards, `Camavel.Gate`, pure `Post_policy` and `Attachment_policy`, `Trusted_proxy`, CSRF, and security headers | Alpha workspace preview |
| [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage) | Migration `0006`, streaming `multipart_form-eio` uploads, magic-byte MIME sniffing, atomic `Storage.Local`, and authorized downloads | Alpha workspace preview |
| [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture) | Migration `0007`, `Camavel.Mail.Mailable`, `storage/mail-capture`, dev-only `/_dev/mail`, and transactional `Mail.queue` | Alpha workspace preview |
| [Chapter 7: Testing and verification](/tutorial/07-testing-and-verification) | Dual-dialect `Db_harness`, `Test_client`, `Query_counter`, `contract:generate --check`, `vue-tsc`, `db:check`, and `skills:check` | Alpha workspace preview |

Start with [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
