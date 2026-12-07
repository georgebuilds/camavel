---
name: testing-and-cli
description: Use when writing offline policy tests, Auth_harness, Storage.Fake, Mail_assertions, Query_counter, Db_harness suites, or running camavel CLI commands and skills:check.
---

# Testing and CLI

## Layered test harnesses (`Camavel_test`)
- Test pure domain smart constructors, `Post_policy`, `Attachment_policy`, `Mime_sniff`, and `Mail.Header` offline in milliseconds with `Alcotest` and `QCheck2` without Eio or a database.
- Exercise HTTP, CSRF, Inertia v3, HTMX, and streaming multipart upload flows in-process with `Camavel_test.Test_client` (`post_multipart`, `post_inertia_multipart`, `parse_inertia_page`, automatic cookie jar and `XSRF-TOKEN` propagation).
- Use `Camavel_test.Auth_harness` (`fast_password_cost`, `acting_as`, `extract_reset_token_from_mail`) for deterministic authentication feature tests without slow production Argon2id costs.
- Use `Camavel_test.Env_mock.with_mock_env`, fault-injecting `Camavel.Storage.Fake` (`fail_next_on`, `delete_calls`), and `Camavel_test.Mail_assertions` (`assert_mailable_sent`, `assert_both_bodies_present`, `find_link_matching`) to verify rollback cleanup and dual-body mailables in memory.
- Run database tests on both SQLite 3 WAL and PostgreSQL 16 with `Camavel_test.Db_harness.dual_dialect_cases`, and prevent N+1 regressions with `Camavel_test.Query_counter.with_max_queries`.

```ocaml
let assert_mail_and_storage_fakes () =
  let mail_fake = Camavel.Mail.Fake.make () in
  Camavel_test.Mail_assertions.assert_nothing_sent mail_fake;
  let storage_fake = Camavel.Storage.Fake.make () in
  Camavel.Storage.Fake.fail_next_on storage_fake `Put (`Io_error "disk full");
  let _fast_cost : Camavel.Auth.Password.cost =
    Camavel_test.Auth_harness.fast_password_cost
  in
  Camavel.Storage.Fake.keys storage_fake

let assert_health_and_query_budget (handler : Camavel_http.Middleware.handler) =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let client = Camavel_test.Test_client.make ~sw handler in
  let resp =
    Camavel_test.Query_counter.with_max_queries ~label:"healthz" ~max:0
      (fun () ->
        Camavel_test.Test_client.get ~headers:[ ("X-Request-Id", "req-test-1") ]
          client "/healthz")
  in
  Camavel_test.Test_client.assert_status 200 resp;
  let _ready = Camavel_test.Test_client.get client "/readyz" in
  ()
```

## Daily CLI workflow (`camavel`)
- Verify the local toolchain and macOS Homebrew C paths with `camavel doctor --json`.
- Run supervised live reloads and Vite HMR together with `camavel dev` (or `camavel dev --no-vite` for backend-only loops); inspect captured dev emails at `/_dev/mail` in development mode.
- Explore pure domain modules offline or run transaction-scoped queries with `camavel tinker` (preloading `Dev.with_env` and `Dev.with_tx`) or `camavel tinker --eval '<expr>' --json`.
- Scaffold formatted `.mli`/`.ml` pairs with `camavel make:controller`, `make:request`, `make:model`, `make:job`, `make:policy`, `make:mail`, and `make:migration`.
- Run durable background workers with `camavel queue:work --queues default,mail --json` (pass `--once` to drain a single job in scripts or `--no-listen` behind transaction-mode poolers), inspect dead letters with `camavel queue:failed --json`, and replay archived jobs with `camavel queue:retry (<id> | --all) --json`.
- Inspect and run cron-scheduled maintenance tasks with `camavel schedule:list --json`, `camavel schedule:run --now ISO8601 --json`, and `camavel schedule:work --poll-interval-ms 1000 --drain-timeout 30.0`.
- Inspect and manage durable workflows with `camavel workflow:list --json`, `camavel workflow:inspect <run-id> --json`, `camavel workflow:retry <run-id> --json`, and `camavel workflow:cancel <run-id> --json`.
- Run production preflight checks with `camavel config:check --env production --tls-min-days 14 --json` (validating `APP_KEY` entropy, HTTPS `APP_URL`, PostgreSQL `DATABASE_URL`, Vite manifest and asset files, bounded `TRUSTED_PROXIES` CIDRs, and optional TLS certificate validity and key parity) and container probes with `camavel healthcheck --probe readiness --json`.
- Compile-check all fenced OCaml snippets in `.agents/skills/` with `camavel skills:check --json` (and add `--include-docs` in the Camavel repository to verify documentation `ocaml check` blocks).
