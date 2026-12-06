---
title: Policies and security
description: "Access-indexed GADT route policies, pure Camavel.Gate resource authorization, Trusted_proxy CIDR extraction, CSRF, browser security headers, and production error redaction."
---

# Policies and security

Camavel enforces authorization and browser edge security across four cooperating layers: compile-time route access tiers, pure offline resource policies re-checked inside database transactions, spoof-proof reverse-proxy CIDR parsing, and default browser defense headers with production error redaction.

## Access-indexed route enforcement (`Camavel_http.Router`)

Every route descriptor in `shared/web_paths.ml` and `shared/api_paths.ml` carries a phantom `Route.Auth.level` witness (`Auth.Public`, `Auth.Authenticated`, or `Auth.Verified`). Mounting a route with the wrong constructor (`Router.public`, `Router.authenticated`, or `Router.verified`) fails OCaml type-checking before a binary is produced.

- **`Router.Web`:** Unauthenticated browser or Inertia requests to `Auth.authenticated` or `Auth.verified` routes record a sanitized relative target under `Router.Web.intended_url_session_key` (`"auth.intended_url"`) on `GET` requests (rejecting `//evil.example`, backslashes, control characters, auth endpoints, and `/_dev/`) and redirect to `/login` (`302` / `303` with `Vary: X-Inertia`). Authenticated requests with `email_verified_at = None` hitting `Auth.verified` receive HTTP `403` with `X-Camavel-Auth-Reason: email_unverified`.
- **`Router.Api`:** Unauthenticated requests return HTTP `401 Unauthorized` JSON (`{"error":"unauthenticated","message":"Authentication required."}`); unverified principals on `Auth.verified` routes return HTTP `403 Forbidden` JSON (`{"error":"email_unverified","message":"Email address verification is required."}`).

## Pure resource authorization (`Camavel.Gate`)

`Camavel.Gate` provides pure, zero-I/O authorization combinators (`decision = Allow | Deny of string`, `allow`, `deny`, `allow_if`, `deny_if`, `all`, `any`, `authorize`, `authorize_exn`, and `to_response`). Starter policies in `starter/app/policies/post_policy.ml` and `starter/app/policies/attachment_policy.ml` execute offline in milliseconds without booting Eio or opening a database connection.

```ocaml
(* Pure authorization check in starter/app/policies/post_policy.ml *)
let publish ~verified (post : Starter_app.Domain.Posts.post) =
  Camavel.Gate.allow_if
    (Starter_shared.Ids.User_id.equal
       (Camavel_http.Session.Verified_principal.user_id verified)
       post.author_id)
    ~reason:"Only the post author can publish this post."
```

Scaffold new `Camavel.Gate` policy pairs with:

```sh
camavel make:policy Comment --json
```

Mutating operations in `Starter_app.Services.Publishing_service` (`update_post`, `publish_post`, and `delete_post`) re-evaluate `Post_policy` inside `Camavel_db.Tx.transaction` on the freshly loaded row before issuing SQL writes, rolling back cleanly with `Error (`Forbidden err)` if authorization fails from any caller.

## Trusted proxies (`Camavel_http.Trusted_proxy`)

Camavel does not trust any reverse proxies by default (`Trusted_proxy.none`). Set `TRUSTED_PROXIES` to a comma-separated list of IPv4 CIDRs, IPv6 CIDRs, bare IPs, or `"unix"` (for local Unix domain sockets):

```sh
TRUSTED_PROXIES="10.0.0.0/8,2001:db8:1::/48,unix"
```

- When the immediate socket peer is not matched by `TRUSTED_PROXIES`, `Trusted_proxy.resolve` ignores all `X-Forwarded-*` headers completely and returns the peer IP with `scheme = Http`.
- When the immediate socket peer is trusted, `Trusted_proxy.resolve` normalizes IPv4-mapped IPv6 peers (`::ffff:0:0/96`), walks `X-Forwarded-For` right-to-left stopping at the first non-trusted IP, and resolves `X-Forwarded-Proto` from the rightmost value.

## CSRF, security headers, body caps, and error redaction

- **Defense-in-depth CSRF (`Camavel_http.Csrf`):** On `POST`, `PUT`, `PATCH`, `DELETE`, and `QUERY`, `Csrf.verify` rejects `Sec-Fetch-Site: cross-site`, validates normalized `Origin` (rejecting `"null"`, paths, and userinfo) or `Referer` against `ALLOWED_ORIGINS`, and compares 32-byte SHA-256 digests with `Eqaf.equal`, returning HTTP `419` on mismatch across Web and session-authenticated `/api/*` routes. Stateless routes without cookie principals may opt out explicitly via `~csrf_policy:Csrf.Exempt_stateless`.
- **Browser security headers (`Camavel_http.Security`):** `Security.middleware` emits strict production `Content-Security-Policy` (`script-src 'self'`, compatible with Inertia v3's `<script type="application/json" data-page="app">` block without `'unsafe-inline'`), `X-Content-Type-Options: nosniff`, `Referrer-Policy: strict-origin-when-cross-origin`, `X-Frame-Options: DENY`, authenticated `Cache-Control: no-store, private` (preserving `public, max-age=31536000, immutable` on `/build/*` assets), and conditional `Strict-Transport-Security` strictly when the effective request scheme is HTTPS.
- **Per-route body caps:** `Router` enforces per-route `~max_body_bytes` overrides and global `MAX_BODY_BYTES`, rejecting oversize `Content-Length` headers before reading body bytes and aborting oversize chunked streams early with HTTP `413 Content Too Large` and `Connection: close`.
- **Production error boundary and leak guard (`Camavel.Error_boundary`):** Re-raises `Eio.Cancel.Cancelled` untouched, translates `Gate.Forbidden` (`403`), `Payload_too_large` (`413`), and `Record_not_found` (`404`), emits generic `err_<32-hex>` `500` responses in `APP_ENV=production` while scrubbing `Secret.t` encodings, `Database_url.t` credentials, sensitive headers, and SQL statements from logs, and enables `Security.Response_leak_guard` in development and test modes to trap accidental secret emission immediately.

See [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security) and [Environment variables](/reference/configuration) for runnable verification commands.
