---
title: Personal access tokens (camavel_sanctum)
description: "Sanctum-style personal access tokens for Camavel: hashed bearer credentials, strict Authorization parsing, registered fail-closed abilities, required expiry, dual-dialect storage, and an audit trail."
---

# Personal access tokens (`camavel_sanctum`)

`camavel_sanctum` is an official optional MIT package for applications that expose an API to scripts, agents, or native clients. A personal access token is a hashed database row owned by a `users` record, carrying an explicit set of registered abilities, a required expiry, and an audit trail. It is Sanctum-shaped, with four Camavel-specific choices:

- `Session.Principal.t` does not change. A bearer token authenticates through the router's existing `load_principal` seam, and abilities travel in a typed request attribute.
- Abilities match exact names and fail closed. A route can enter a token scope only after it declares what it requires.
- Expiry is required by default, with a 90-day default lifetime and a one-year maximum.
- Revocation keeps the row, so a later attempt to use a dead token can be seen by its owner and by the audit trail.

The package is opt-in. Applications that do not accept bearer credentials do not depend on it, and the core `camavel` runtime does not pull it in.

::: warning Phase 2 authentication
Token generation, strict `Authorization` parsing, dual-dialect storage, the first migration, the authenticating middleware, exact ability requirements, and the fail-closed token scope are implemented. The installed `camavel-sanctum` command creates, lists, shows, revokes, and prunes tokens. The ability registry, management API, and settings page are planned separately. Ability names match exactly in this release; `posts:*` and `*` are not yet wildcards.
:::

## Installation

Add the package to the application workspace together with the core packages it builds on:

```bash
opam install camavel_sanctum
```

Then add `camavel_sanctum` to the `(libraries ...)` stanza of the server library that handles API routes. The package depends on `camavel`, `camavel_shared`, `camavel_db`, `camavel_migrations`, and `camavel_http` at the same version, so it always matches the core it was tested with.

Feature suites that need to mint a token add the test-only sublibrary:

```
(libraries camavel_sanctum.testing)
```

## Operator commands

Installing `camavel_sanctum` puts `camavel-sanctum` on the opam switch’s path. Run it against the application database after applying the token migrations. It reads `--database-url`, then `DATABASE_URL`, then `DATABASE_URL` in the project’s `.env` file.

```bash
camavel-sanctum token:create --user operator@example.com --name "Deploy reader" --ability posts:read --expires-in 30d --json
camavel-sanctum token:list --user operator@example.com --include-revoked
camavel-sanctum token:show "$LOOKUP_ID" --json
camavel-sanctum token:revoke "$LOOKUP_ID" --reason "Retired deploy reader"
camavel-sanctum token:revoke-user --user operator@example.com --reason "Account credential rotation"
camavel-sanctum token:prune --dry-run --retention-days 30 --event-retention-days 365 --json
```

Use an existing user email and repeat `--ability` for each exact ability the routes require. The default lifetime is 90 days, with a maximum of 365 days. Durations accept `s`, `m`, `h`, `d`, and `w`.

Creation prints the bearer token once on stdout. With `--json`, capture `data.token` in a secret store and save `data.lookupId` for inspection and revocation. Without `--json`, stdout contains only the bearer token. The token format also carries the public lookup id as described below. Revocation takes that lookup id in place of the bearer credential. It records an audit event, optionally with a reason, and the token fails authentication on its next use. Revoking an unknown or already revoked lookup id returns a nonzero exit status. All operator commands accept `--json` for a schema-versioned response.

`token:list` shows active and expired tokens across all owners, newest first. Use `--user EMAIL` to filter by owner and `--include-revoked` to include revoked rows. JSON returns the count and token metadata in `data.count` and `data.tokens`.

`token:show LOOKUP_ID` shows one token, including revoked or expired tokens, and up to 50 recent audit events. Use its public 12-character lookup id. JSON returns `data.token` and `data.events`. Event output includes the event type, actor, and time. Event details and IP addresses are omitted. Stored metadata with credential-shaped strings is redacted.

`token:revoke-user --user EMAIL` revokes every unrevoked token for the account, including expired tokens. The optional `--reason` is stored in each changed token’s audit event. The changes and their events commit together. A repeat succeeds with zero changes. An unknown account returns a nonzero exit status. JSON reports `data.count` and the changed public handles in `data.lookupIds`.

`token:prune` deletes token rows whose expiry or revocation timestamp is strictly older than the token cutoff. It separately deletes audit events whose timestamp is strictly older than the audit cutoff. Each cutoff is the current time minus its retention period. The default periods are 30 days for tokens and 365 days for events. Use positive whole days with `--retention-days` and `--event-retention-days` to override them. Use `--dry-run` to preview counts, then omit it to apply the policy. Human and JSON reports include both cutoffs and row counts. Retained audit events keep their public lookup id when the token row is removed.

The full starter registers `framework.sanctum.prune_tokens` with the application scheduler at midnight in the scheduler’s timezone (UTC by default). With the scheduler running, it applies the same policy using `SANCTUM_RETENTION_DAYS` and `SANCTUM_EVENT_RETENTION_DAYS` from the scheduler process environment. The minimal starter templates do not register this task.

## Token format

A token is one string with four parts:

| Part | Shape | Purpose |
| --- | --- | --- |
| Prefix | `cmv_pat_` by default, configurable at startup | Lets a secret scanner and a person recognize a Camavel token. |
| Lookup id | 12 base62 characters | The public handle. It finds the row through a unique index and is safe to log. |
| Secret | 43 base62 characters, about 256 bits | The credential. Only its SHA-256 hex digest is stored. |
| Checksum | 6 base62 characters of a CRC-32 over the lookup id and secret | Rejects a mistyped or truncated token without a query. It is not a security control. |

The default token is 69 bytes. Parsing rejects a wrong prefix, a wrong length, non-base62 characters, and a bad checksum before any query, and refuses input longer than 256 bytes.

```ocaml check
let issue () =
  let token = Camavel_sanctum.Token.generate () in
  let plain =
    Camavel_sanctum.Token.Plain.reveal (Camavel_sanctum.Token.plain token)
  in
  (Camavel_sanctum.Token.lookup_id token, Camavel_sanctum.Token.hash token, plain)
```

`Token.Plain.t` is abstract and prints as `<REDACTED>` through its own printers. The revealed string is meant for the one response that creates the token; every other surface uses the lookup id.

## Bearer parsing

`Camavel_sanctum.Bearer` accepts exactly one `Authorization` header. The scheme is matched case-insensitively, the value must be separated by one or more spaces, and the token must be non-empty, free of whitespace and control characters, and at most 256 bytes. A repeated header is refused because the credential would be ambiguous.

```ocaml check
let presented_token req =
  match Camavel_sanctum.Bearer.of_request req with
  | Ok (Some token) -> Some token
  | Ok None -> None
  | Error _ -> None
```

A request without a bearer header, or with another scheme, takes the cookie path. A malformed or repeated bearer header is refused and does not fall back to the cookie.

## Wire token authentication

Three wiring points in the application handler are enough. First, `load_principal` reads the credential before the session, so a token request reaches every `Router.authenticated` and `Router.verified` handler as its owner:

```ocaml check
let load_principal req =
  match Camavel_sanctum.Credential.principal req with
  | Some principal -> Some principal
  | None -> (
      match
        Camavel_http.Request.attr Camavel_http.Session_store.Middleware.session_key
          req
      with
      | Some session -> Camavel_http.Session.principal session
      | None -> None)
```

The authenticating middleware needs the database pool, a clock, and a function that resolves an owner id to the current principal. The package does not assume a users table shape, so an application passes its own account repository:

```ocaml check
let authenticate ~pool ~app_key ~clock ~principal_of_user_id =
  Camavel_sanctum.Middleware.authenticate_with_failure_limit ~pool ~app_key
    ~clock ~find_token:(Camavel_sanctum.Store.find_by_lookup_id pool)
    ~principal_of_user_id ()
```

On matched token-enabled routes, the starter checks a client address's bearer failure budget before looking up a token. It uses the address resolved by trusted-proxy middleware and the existing SQL-backed `auth_rate_buckets` table. Twenty failed authentications in a five-minute window exhaust the budget. Further bearer attempts from that address receive JSON `429 rate_limited` with `Retry-After` until the window expires. Successful authentication leaves the failure count in place, and cookie-only requests bypass this budget. Attempts already admitted when the bucket fills can finish. Applications using this middleware need the auth throttle table and must mount it after trusted-proxy resolution. Refused attempts with a known token are recorded in `personal_access_token_events`. The plain `Camavel_sanctum.Middleware.authenticate` does not limit those writes, so use `authenticate_with_failure_limit` on public routes. If an audit or last-use write fails, the request continues.

Second, API CSRF skips a request that carries a credential, because a bearer header cannot be attached by a forged form and a cross-origin script request with a custom header needs a preflight Camavel does not answer:

```ocaml check
let api_csrf_mw ~verify ~next req =
  if Option.is_some (Camavel_sanctum.Credential.get req) then next req
  else verify req

let _skip_credential_request = api_csrf_mw
```

Third, the API rate limit keys a token request by its public lookup id and falls back to the existing user-or-IP key for a cookie request:

```ocaml check
let api_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"starter.api" ~limit:120
      ~key_by:(Camavel_sanctum.Rate.key_by ~proxies ());
  ]
```

## Fail-closed token scopes

`requires` attaches an ability requirement to one route, and `token_scope` accepts only guarded routes. A bare `Router.entry` does not typecheck, so a route cannot enter a token scope without declaring what a token must hold:

```ocaml check
let token_routes ~authenticate =
  Camavel_sanctum.Middleware.token_scope ~authenticate
    [
      Camavel_sanctum.Middleware.requires
        (Camavel_sanctum.Ability.All [ "posts:read" ])
        (Camavel_http.Router.authenticated
           Starter_shared.Api_paths.api_posts_index
           (fun () _principal () _req ->
             Camavel_http.Response.empty Camavel_http.Status.ok));
    ]
```

`token_scope` runs authentication first, then any `~middleware` you pass (a rate limiter and CSRF policy see the credential), then the ability check. A session request carries no credential and passes the ability check unchanged. A token without a required ability gets `403 insufficient_scope` with a `WWW-Authenticate` challenge; within the failure budget, a malformed, unknown, expired, revoked, or wrong-secret token gets the same `401 invalid_token` answer and never falls back to a presented cookie.

`Credential.get` is `None` for a cookie request, so a handler can tell how the request authenticated. `Credential.principal` returns the owner, `Credential.lookup_id` returns the public handle, and `Credential.abilities` returns the token's exact names.

## Cookie and CSRF behavior

In the starter, a matched token-enabled API route records whether the request carries a bearer header before authenticating it. `Camavel_http.Session_store.Middleware.wrap` reads that request-local flag through `~skip_persist` after dispatch. The session is available during the request, and the session middleware skips the store write and cookie updates when the flag is set. Browser routes and cookie-authenticated API requests follow their usual session lifecycle, including login rotation and logout.

The token routes themselves are not token scopes. Management routes later in this series require a session, keep `Csrf.Enforce`, and cannot be reached with a token.

## Test helper

`Camavel_sanctum.testing` issues a real database row for a feature suite and returns the one-time plain string:

```ocaml check
let issue_token ~clock ~pool ~user_id =
  Camavel_sanctum_testing.issue ~clock ~pool ~user_id
    ~abilities:[ "posts:read" ] ()
```

The helper uses the same `Token`, `Store.insert`, and migration as production code. `authorization_header issued` returns the `("Authorization", "Bearer ...")` pair for a test client.

## The pieces

| Module | Purpose |
| --- | --- |
| `Camavel_sanctum.Token` | Generate, parse, checksum, and hash tokens. `Token.Plain.t` is abstract and prints as `<REDACTED>`. |
| `Camavel_sanctum.Bearer` | Strict `Authorization` header parsing: one header, any letter case for the scheme, and a bounded length. |
| `Camavel_sanctum.Store` | Dual-dialect queries for `personal_access_tokens` and `personal_access_token_events`, registered in `Camavel_db.Query_registry`. |
| `Camavel_sanctum.Ability` | Requirement shapes and exact-name matching. |
| `Camavel_sanctum.Credential` | The typed request attribute carrying the token id, owner principal, abilities, and expiry. |
| `Camavel_sanctum.Middleware` | The authenticating middleware, `requires`, and the fail-closed `token_scope`. |
| `Camavel_sanctum.Rate` | The per-token rate-limit key extractor. |

## Storage outline

Two tables are added by the package's own migration source, in a PostgreSQL and a SQLite variant:

- `personal_access_tokens` stores the owner, a public 12-character `lookup_id`, the SHA-256 `token_hash`, the ability array, the origin, the creation and expiry times, the last-used time, and the revocation state. `ON DELETE CASCADE` removes a user's tokens.
- `personal_access_token_events` stores creation, first use, revocation, rotation, and refusal events. Events outlive pruned token rows and keep their `lookup_id`, so an operator can reconstruct a token's history from the database alone. The middleware records first use once, refreshes last use at most once per minute, and records refused attempts for known tokens. Unknown handles and malformed credentials produce no token event.

A password reset in the full starter revokes all of the account’s unrevoked Sanctum tokens with reason `password_reset` and records one `revoked` audit event per changed token. The password update, browser session revocation, token revocations, and audit events commit together.

The full secret is never stored. Only the hash is written, and the plain text is returned once, to the caller that created the token.

The package embeds the SQL and registers its migration source under the `camavel_sanctum` namespace:

```ocaml check
let migration_source ~directory =
  Camavel_sanctum.Store.Migration.source ~directory
```

The starter ships the same pair as `0009_create_personal_access_tokens.sql` and `.sqlite.sql` for its single-directory migration runner, and a feature test asserts the copy matches the embedded SQL exactly.

Every query is registered for both dialects through `Camavel_db.Query_registry`, and the tests run every case with `Camavel_test.Db_harness.dual_dialect_cases`. The schema rejects a short hash, an expiry that is not after creation, and a revocation timestamp without a reason, and the indexes cover lookup, owner listing, active counts, wallet unlinking, last-used writes, and pruning.

## Related pages

- [Package isolation and licensing](/v0.3/concepts/packages-and-drivers)
- [Authentication and sessions](/v0.3/guide/authentication-and-sessions)
- [Policies and security](/v0.3/guide/policies-and-security)
