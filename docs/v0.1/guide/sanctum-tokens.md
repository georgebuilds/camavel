---
title: Personal access tokens (camavel_sanctum)
description: "Sanctum-style personal access tokens for Camavel: hashed bearer credentials, strict Authorization parsing, registered fail-closed abilities, required expiry, dual-dialect storage, and an audit trail."
---

# Personal access tokens (`camavel_sanctum`)

`camavel_sanctum` is an official optional MIT package for applications that expose an API to scripts, agents, or native clients. A personal access token is a hashed database row owned by a `users` record, carrying an explicit set of registered abilities, a required expiry, and an audit trail. It is Sanctum-shaped, with four Camavel-specific choices:

- `Session.Principal.t` does not change. A bearer token authenticates through the router's existing `load_principal` seam, and abilities travel in a typed request attribute.
- Abilities are registered and fail closed. Issuing a token with an unknown ability fails, and a route can enter a token scope only after it declares what it requires.
- Expiry is required by default, with a 90-day default lifetime and a one-year maximum.
- Revocation keeps the row, so a later attempt to use a dead token can be seen by its owner and by the audit trail.

The package is opt-in. Applications that do not accept bearer credentials do not depend on it, and the core `camavel` runtime does not pull it in.

::: warning Phase 1 scaffold
This package is being delivered in phases. The first phase publishes the package, its opam metadata, and the documentation plumbing. Token generation, checksums, SHA-256 hashing, strict `Authorization` parsing, dual-dialect storage for `personal_access_tokens` and `personal_access_token_events`, and the first migration are implemented. The authenticating middleware, abilities, and the operator commands arrive in the pull requests that follow. The API signatures below are the intended shape and are confirmed as each module lands.
:::

## Installation

Add the package to the application workspace together with the core packages it builds on:

```bash
opam install camavel_sanctum
```

Then add `camavel_sanctum` to the `(libraries ...)` stanza of the server library that handles API routes. The package depends on `camavel`, `camavel_shared`, `camavel_db`, `camavel_migrations`, and `camavel_http` at the same version, so it always matches the core it was tested with.

## Token format

A token is one string with four parts:

| Part | Shape | Purpose |
| --- | --- | --- |
| Prefix | `cmv_pat_` by default, configurable at startup | Lets a secret scanner and a person recognize a Camavel token. |
| Lookup id | 12 base62 characters | The public handle. It finds the row through a unique index and is safe to log. |
| Secret | 43 base62 characters, about 256 bits | The credential. Only its SHA-256 hex digest is stored. |
| Checksum | 6 base62 characters of a CRC-32 over the lookup id and secret | Rejects a mistyped or truncated token without a database query. It is not a security control. |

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

## Intended pieces

| Module | Purpose |
| --- | --- |
| `Camavel_sanctum.Token` | Generate, parse, checksum, and hash tokens. `Token.Plain.t` is abstract and prints as `<REDACTED>`. |
| `Camavel_sanctum.Bearer` | Strict `Authorization` header parsing: one header, any letter case for the scheme, and a bounded length. |
| `Camavel_sanctum.Store` | Dual-dialect queries for `personal_access_tokens` and `personal_access_token_events`, registered in `Camavel_db.Query_registry`. |
| `Camavel_sanctum.Credential` | The typed request attribute carrying the token id, owner principal, abilities, and expiry. |
| `Camavel_sanctum.Middleware` | The authenticating middleware and the session-only management scope. |
| `Camavel_sanctum.Ability` | The ability registry, wildcard grammar, matching, and enforcement middleware. |

## Storage outline

Two tables are added by the package's own migration source, in a PostgreSQL and a SQLite variant:

- `personal_access_tokens` stores the owner, a public 12-character `lookup_id`, the SHA-256 `token_hash`, the ability array, the origin, the creation and expiry times, the last-used time, and the revocation state. `ON DELETE CASCADE` removes a user's tokens.
- `personal_access_token_events` stores creation, first use, revocation, rotation, and refusal events. Events outlive pruned token rows and keep their `lookup_id`, so an operator can reconstruct a token's history from the database alone.

The full secret is never stored. Only the hash is written, and the plain text is returned once, to the caller that created the token.

The package embeds the SQL and registers its migration source under the `camavel_sanctum` namespace:

```ocaml check
let migration_source ~directory =
  Camavel_sanctum.Store.Migration.source ~directory
```

Every query is registered for both dialects through `Camavel_db.Query_registry`, and the tests run every case with `Camavel_test.Db_harness.dual_dialect_cases`. The schema rejects a short hash, an expiry that is not after creation, and a revocation timestamp without a reason, and the indexes cover lookup, owner listing, active counts, wallet unlinking, last-used writes, and pruning.

## Related pages

- [Package isolation and licensing](/v0.1/concepts/packages-and-drivers)
- [Authentication and sessions](/v0.1/guide/authentication-and-sessions)
- [Policies and security](/v0.1/guide/policies-and-security)
