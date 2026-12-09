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
This package is being delivered in phases. The first phase publishes the package, its opam metadata, and the documentation plumbing with an empty library. Token generation, strict `Authorization` parsing, dual-dialect storage, the authenticating middleware, abilities, and the operator commands arrive in the pull requests that follow. The API signatures below are the intended shape and are confirmed as each module lands.
:::

## Installation

Add the package to the application workspace together with the core packages it builds on:

```bash
opam install camavel_sanctum
```

Then add `camavel_sanctum` to the `(libraries ...)` stanza of the server library that handles API routes. The package depends on `camavel`, `camavel_shared`, `camavel_db`, `camavel_migrations`, and `camavel_http` at the same version, so it always matches the core it was tested with.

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

## Related pages

- [Package isolation and licensing](/v0.1/concepts/packages-and-drivers)
- [Authentication and sessions](/v0.1/guide/authentication-and-sessions)
- [Policies and security](/v0.1/guide/policies-and-security)
