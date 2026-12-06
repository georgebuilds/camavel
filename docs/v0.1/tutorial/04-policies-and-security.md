---
title: "Chapter 4: Policies and browser security"
description: "Bind access-indexed GADT routes, author pure zero-I/O Camavel.Gate policies, recheck permissions inside Publishing_service transactions, configure Trusted_proxy CIDRs, and verify CSRF, CSP, and Error_boundary scrubbing."
---

# Chapter 4: Policies and browser security

## Goal and prerequisites

In this chapter you lock down every route, resource action, proxy hop, and HTTP response boundary in the Team Publishing App so unauthenticated or unverified requests cannot reach protected handlers, cross-team and non-author mutations fail deterministically, reverse-proxy headers cannot be spoofed, and production `500` errors never leak secrets or SQL. You build on [Chapter 3: Validation, smart types, and Patch](/v0.1/tutorial/03-validation-and-patch).

## Files touched

- `starter/shared/web_paths.{mli,ml}` and `starter/shared/api_paths.{mli,ml}`
- `starter/app/policies/post_policy.{mli,ml}` and `starter/app/policies/attachment_policy.{mli,ml}`
- `starter/app/services/publishing_service.{mli,ml}`
- `starter/app/routes/web.{mli,ml}` and `starter/app/routes/api.{mli,ml}`
- `starter/test/unit/test_policies.ml` and `starter/test/security/route_policy_compile_fail.t`

## Step-by-step implementation

### 1. Bind access-indexed GADT routes in `web.ml` and `api.ml`

Routes in `starter/shared/web_paths.ml` and `starter/shared/api_paths.ml` encode their access tier directly in the type system:

- `Api_paths.healthz`, `Api_paths.readyz`, `Web_paths.login_show`, and `Web_paths.register_show` use `Route.Auth.Public` -> bound via `Router.public`.
- `Web_paths.posts_edit`, `posts_update`, and `Api_paths.api_posts_update` use `Route.Auth.Authenticated` -> bound via `Router.authenticated`, injecting `Session.Principal.t`.
- `Web_paths.posts_publish` (`POST /posts/:post_id/publish`) and `Api_paths.api_posts_publish` use `Route.Auth.Verified` -> bound via `Router.verified`, injecting `Session.Verified_principal.t`.

Attempting to bind a verified route on `Router.authenticated` fails at compile time before the application can link:

```ocaml check compile-fail
(* expect-error: Type Camavel_shared.Route.Auth.verified is not compatible with type Camavel_shared.Route.Auth.authenticated *)
let _invalid_publish_mount =
  Camavel_http.Router.authenticated Starter_shared.Web_paths.posts_publish
    (fun () _principal _post_id _req ->
      Camavel_http.Response.empty Camavel_http.Status.ok)
```

### 2. Author pure zero-I/O `Post_policy` and `Attachment_policy` modules

`Starter_app.Policies.Post_policy` and `Starter_app.Policies.Attachment_policy` return `Camavel.Gate.decision` (`Allow | Deny of string`) without touching Eio or a database, so `starter/test/unit/test_policies.ml` verifies every ownership, team, draft, and visibility edge case offline in milliseconds.

```ocaml check
let authorize_publish
    ~(verified : Camavel_http.Session.Verified_principal.t)
    ~(active_team : Starter_shared.Ids.Team_slug.t)
    (post : Starter_app.Domain.Posts.post) :
    (unit, Camavel.Gate.Error.t) result =
  Camavel.Gate.authorize
    (Starter_app.Policies.Post_policy.publish ~verified ~active_team post)
```

### 3. Re-run `Camavel.Gate.authorize` inside `Publishing_service` transactions

`Starter_app.Services.Publishing_service.update_post`, `publish_post`, and `delete_post` open `Camavel_db.Tx.transaction`, reload the current `posts` row, and re-evaluate `Post_policy` before executing `UPDATE`, `DELETE`, or `Jobs.enqueue`. That ensures CLI tasks, `tinker` scripts, and background workers enforce the exact same ownership rules as HTTP controllers.

```ocaml check
let publish_through_service
    ~(clock : float Eio.Time.clock_ty Eio.Resource.t)
    ~(db : Camavel_db.Pool.t)
    ~(verified : Camavel_http.Session.Verified_principal.t)
    ~(active_team : Starter_shared.Ids.Team_slug.t)
    ~(post_id : Starter_shared.Ids.Post_id.t) =
  Starter_app.Services.Publishing_service.publish_post ~clock ~db ~verified
    ~active_team ~post_id
```

### 4. Configure `TRUSTED_PROXIES`, CSRF/CSP headers, and `Error_boundary`

- Set `TRUSTED_PROXIES` only when deploying behind a reverse proxy (for example `TRUSTED_PROXIES="10.0.0.0/8,unix"`). When unset, `Trusted_proxy.none` ignores all `X-Forwarded-*` headers so clients cannot spoof IP addresses or HTTPS scheme.
- `Camavel_http.Csrf.verify` checks `Sec-Fetch-Site`, normalized `Origin`/`Referer` against `ALLOWED_ORIGINS`, and `Eqaf.equal` SHA-256 token digests on every state-changing request (`419` on mismatch).
- `Camavel_http.Security.middleware` applies strict production CSP (`script-src 'self'`, zero `'unsafe-inline'`), `X-Content-Type-Options: nosniff`, `X-Frame-Options: DENY`, `Referrer-Policy: strict-origin-when-cross-origin`, route body caps (`413`), and conditional HSTS on HTTPS.
- `Camavel.Error_boundary.wrap` scrubs `APP_KEY`, database credentials, sensitive headers, and raw SQL from structured logs and emits generic `err_<32-hex>` `500` payloads under `APP_ENV=production`.

## Observable checkpoint

1. Run the millisecond offline policy suite, the GADT compile-fail cram suite, and the security feature tests:

```bash
dune exec starter/test/unit/test_policies.exe
dune runtest starter/test/security starter/test/feature
```

2. Inspect resolved route access tiers (`public`, `authenticated`, `verified`):

```bash
dune exec camavel -- route:list --json
```

3. Verify that an authenticated but unverified user sending `POST /posts/:post_id/publish` receives HTTP `403 Forbidden` with `X-Camavel-Auth-Reason: email_unverified` on Web routes and `{"error":"email_unverified",...}` on `/api/posts/:post_id/publish`.

## Next chapter and related core concept

Continue to [Chapter 5: File uploads and local storage](/v0.1/tutorial/05-uploads-and-storage), and review [Policies and security](/v0.1/guide/policies-and-security) and [Routing and dual-mode contracts](/v0.1/concepts/routing-and-contracts).
