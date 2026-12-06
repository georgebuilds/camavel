---
title: "Chapter 7: Testing and verification"
description: "Choose the fastest Camavel test layer, enforce Query_counter N+1 budgets, author Dune cram compile-fail boundary proofs, and run the complete 11-command full-stack verification sequence."
---

# Chapter 7: Testing and verification

## Goal and prerequisites

In this final chapter you bring every invariant from Chapters 1 through 6 into a fast, repeatable verification workflow covering offline unit and property tests, in-memory HTTP/Inertia/HTMX feature tests, dual-dialect SQLite 3 and PostgreSQL 16 database suites, deterministic N+1 query ceilings, negative compile-fail cram proofs, TypeScript/Vue compilation, and documentation snippet verification. You build on [Chapter 6: Typed mail and dev capture](/v0.1/tutorial/06-typed-mail-and-capture).

## Files touched

- `starter/test/unit/{test_policies,storage_and_sniff_test,test_starter_config}.ml`
- `starter/test/domain/{test_domain_types.ml,compile_fail.t}`
- `starter/test/db/{test_models_and_n_plus_1,test_starter_db}.ml`
- `starter/test/feature/{test_auth_inertia,test_auth_htmx_and_api,test_auth_reset_and_throttle,test_posts_inertia,test_posts_htmx,test_posts_patch_and_locking,test_unique_races,test_route_auth_and_security,attachments_feature_test,test_mail_outbox_and_inspector}.ml`
- `starter/test/security/route_policy_compile_fail.t`
- `packages/camavel_cli/test/cli_skills_and_docs_snippets.t`

## Step-by-step implementation

### 1. Match each invariant to the fastest test layer

Camavel structures tests into four explicit tiers so feedback loops stay sub-second for pure logic and comprehensive before merge:

| Layer | Tools & harnesses | Target invariants | Typical runtime |
| --- | --- | --- | --- |
| Offline pure unit & property | `Alcotest`, `QCheck2` | Smart constructors (`Email`, `Post_title`), `Post_policy`, `Attachment_policy`, `Mime_sniff`, `Content_disposition`, `Mail.Header`, `Trusted_proxy`, `Contract_yojson` roundtrips | `< 0.1 s` |
| In-memory feature | `Test_client`, `Env_mock`, `Auth_harness.fast_password_cost`, `Storage.Fake`, `Mail.Fake` + `Mail_assertions` | CSRF `419`, Inertia v3 `303`/`409` envelopes, HTMX `422` swaps, multipart fault rollback, `/_dev/mail` production `404` | `< 0.5 s` |
| Dual-dialect database | `Camavel_test.Db_harness.dual_dialect_cases` (isolated SQLite 3 WAL + PostgreSQL 16 DB per test) | Migrations `0001..0007`, `savepoint_on_unique_field` races, `Patch_sql` `409` locks, transactional `Mail.queue` rollbacks, `Query_counter` ceilings | `1 - 5 s` |
| Compile-fail cram (`.t`) | Dune cram with `OCAML_COLOR=never` | Abstract `.mli` smart constructors, GADT `Route.Auth` downgrades, `Verified_principal.t` forging, `Secret.t` and `Storage.Key.t` contract exclusions, `skills:check --include-docs` | `1 - 3 s` |

### 2. Enforce deterministic `Query_counter` N+1 budgets

On collection endpoints that load posts alongside authors (`Models.Publishing.load_authors`) and attachments (`Models.Attachments.batch_load_for_posts_tx`), wrap the request in `Camavel_test.Query_counter.with_max_queries` so any accidental per-row query loop fails CI deterministically regardless of row count:

```ocaml check
let verify_posts_index_query_budget
    ~(handler : Camavel_http.Middleware.handler)
    ~(store : Camavel_http.Session.Store.t)
    ~(clock : float Eio.Time.clock_ty Eio.Resource.t)
    ~(principal : Camavel_http.Session.Principal.t) =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let client =
    Camavel_test.Test_client.make ~sw handler
    |> Camavel_test.Auth_harness.acting_as ~store ~clock principal
  in
  let resp =
    Camavel_test.Query_counter.with_max_queries ~label:"posts.index" ~max:4
      (fun () -> Camavel_test.Test_client.get_inertia client "/posts")
  in
  Camavel_test.Test_client.assert_status 200 resp
```

### 3. Write deterministic Dune cram compile-fail proofs

Every negative compile-fail `.t` test disables compiler ANSI color escapes at the top so CI diffs stay deterministic across terminals:

```bash
unset CLICOLOR_FORCE OCAML_COLOR
export OCAML_COLOR=never
```

See `starter/test/domain/compile_fail.t`, `starter/test/security/route_policy_compile_fail.t`, and `packages/camavel_cli/test/cli_skills_and_docs_snippets.t` for ready-to-copy patterns verifying abstract types, GADT access levels, and documentation snippet checks.

### 4. Run the complete 11-command full-stack verification sequence

Before opening a pull request or cutting a release, run the complete 11-command verification sequence from the workspace root:

```bash
# 1. Strict CI build across OCaml native, Melange dual-mode shared/, @check, and @fmt
dune build --profile=ci @all @melange @check @fmt

# 2. Full SQLite 3 + offline + cram test suite
dune runtest

# 3. Full PostgreSQL 16 test suite (against a running PG 16 instance)
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
  dune runtest

# 4. PostgreSQL 16 prepared-statement SQL verification
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
  dune exec camavel -- db:check --json

# 5. Live catalog drift verification across migrations 0001..0007
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55432/camavel_test \
  dune exec camavel -- migrate:check-drift --json

# 6. Zero TypeScript / route contract drift
dune exec camavel -- contract:generate --check --json

# 7. Bundled .agents/skills/ + docs/ OCaml snippet compilation
dune exec camavel -- skills:check --include-docs --json

# 8. Vue 3 + TypeScript strict typecheck (vue-tsc)
npm --prefix starter run typecheck

# 9. Production Vite 6 frontend bundle
npm --prefix starter run build

# 10. VitePress documentation site + /llms.txt + /llms-full.txt build
DOCS_ORIGIN=https://georgebuilds.github.io npm --prefix docs run build

# 11. Built docs artifact, link, anchor, search index, and snippet verification
npm --prefix docs run verify:dist && npm --prefix docs run verify:snippets
```

## Observable checkpoint

Confirm all 11 commands above exit `0` with zero compiler warnings, zero formatting diffs, zero schema drift, zero contract drift, and zero snippet or documentation findings.

## Where to go next

You have completed the full seven-chapter Team Publishing App walkthrough. Explore the practical recipes in [Cookbook: Add a typed API endpoint](/v0.1/cookbook/typed-endpoint), [Cookbook: Choose a testing strategy](/v0.1/cookbook/testing-strategies), and the complete [camavel CLI reference](/v0.1/reference/cli).
