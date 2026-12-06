---
title: "Chapter 4: Policies and browser security"
description: "Walkthrough of access-indexed route guards, pure Camavel.Gate policies, transactional service re-verification, Trusted_proxy CIDRs, CSRF, security headers, and error redaction."
---

# Chapter 4: Policies and browser security

This chapter walks through Camavel's route-level access guards, pure offline resource policies, transactional service re-verification, reverse-proxy CIDR trust boundaries, and browser security middleware in `starter/`.

## 1. Static route access tiers (`Web_paths`, `Api_paths`, `Router`)

Starter routes declare their required access level once in `starter/shared/`:

- `Auth.Public`: `/healthz`, `/login`, `/register`, `/forgot-password`, `/reset-password`.
- `Auth.Authenticated`: `/posts`, `/posts/:post_id/edit`, `/posts/:post_id`, `/api/posts/:post_id`.
- `Auth.Verified`: `POST /posts/:post_id/publish` and `POST /api/posts/:post_id/publish`.

When mounted in `starter/app/routes/web.ml` and `starter/app/routes/api.ml`:

- `Router.authenticated` injects `Camavel_http.Session.Principal.t`.
- `Router.verified` injects abstract `Camavel_http.Session.Verified_principal.t`.
- Attempting to mount an `Auth.authenticated` route on `Router.public` or an `Auth.verified` route on `Router.authenticated` fails at compile time.

Verify the compile-fail proofs directly:

```sh
dune runtest starter/test/security
```

## 2. Pure offline policies and transactional re-verification

`Starter_app.Policies.Post_policy` (`view`, `create`, `update`, `publish`, `delete`) and `Starter_app.Policies.Attachment_policy` (`upload`, `download`, `delete` across `Private` and `Team` visibility) are pure OCaml functions returning `Camavel.Gate.decision`. They do not link `eio_main` or open database handles.

```ocaml
let ensure_can_publish
    (verified : Camavel_http.Session.Verified_principal.t)
    (post : Starter_app.Domain.Posts.post) =
  Camavel.Gate.authorize
    (Starter_app.Policies.Post_policy.publish ~verified post)
```

Every mutating action in `Starter_app.Services.Publishing_service` (`update_post`, `publish_post`, and `delete_post`) loads the post inside `Camavel_db.Tx.transaction` and re-runs `Camavel.Gate.authorize` before issuing SQL writes or enqueueing jobs.

Run the offline policy suite and dual-dialect service tests:

```sh
dune exec starter/test/unit/test_policies.exe
dune exec starter/test/feature/test_route_auth_and_security.exe
```

Generate a new policy module formatted with `ocamlformat`:

```sh
camavel make:policy Comment --json
```

## 3. Reverse-proxy CIDRs, CSRF, security headers, and body caps

`Starter_app.Application.make_handler` assembles the edge security stack in order:

1. `Camavel_http.Trusted_proxy.middleware`: validates the immediate socket peer against `TRUSTED_PROXIES`, normalizes `::ffff:0:0/96` dual-stack peers, walks `X-Forwarded-For` right-to-left, and resolves `X-Forwarded-Proto`.
2. `Camavel.Error_boundary.wrap`: re-raises `Eio.Cancel.Cancelled`, maps `Gate.Forbidden` (`403`), `Payload_too_large` (`413`), and `Record_not_found` (`404`), and returns scrubbed generic `err_<32-hex>` `500` responses in production.
3. `Camavel_http.Security.middleware`: applies strict production CSP, `X-Content-Type-Options: nosniff`, `Referrer-Policy`, `X-Frame-Options: DENY`, conditional `Strict-Transport-Security`, authenticated `Cache-Control: no-store, private`, body caps, and dev/test `Response_leak_guard`.
4. `Camavel_http.Csrf.verify`: enforces `Sec-Fetch-Site`, normalized `Origin`/`Referer`, and constant-time SHA-256 `Eqaf.equal` tokens across all Web and session-authenticated `/api/*` mutations.

Run the HTTP security and redaction suites:

```sh
dune exec packages/camavel_http/test/test_trusted_proxy_and_security.exe
dune exec packages/camavel/test/test_gate_and_redaction.exe
```

Continue to [Policies and security](/guide/policies-and-security) or [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage).
