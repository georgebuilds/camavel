---
title: "Chapter 4: Policies and browser security"
description: "Pre-1.0 alpha preview of Chapter 4 covering access-indexed route guards, Camavel.Gate, pure resource policies, Trusted_proxy CIDR checks, and security headers."
---

# Chapter 4: Policies and browser security

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for resource authorization and browser security middleware and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Chapter 4 builds defense-in-depth authorization and HTTP hardening across all starter routes:

1. **Compile-time route access tiers:** Enforce `Auth.Authenticated` and `Auth.Verified` routes in `Router.Web` and `Router.Api` with consistent `401` / login redirect vs. `403` responses.
2. **Pure policies and `Camavel.Gate`:** Test `Post_policy` and `Attachment_policy` offline without Eio or database handles, and enforce them in both controllers and domain actions via `Camavel.Gate.authorize`.
3. **Trusted proxy CIDR validation (`Camavel_http.Trusted_proxy`):** Ignore untrusted `X-Forwarded-*` headers unless the peer address belongs to a configured CIDR block.
4. **Browser security defaults:** Enforce `Origin`, `Sec-Fetch-Site`, CSRF (`419`), `Content-Security-Policy`, `X-Content-Type-Options: nosniff`, `Referrer-Policy`, `X-Frame-Options`, streaming body caps, and secret-leak scrubbing.

```ocaml
(* Preview: pure policy check executed before mutating a post *)
let ensure_can_publish (principal : Camavel_http.Session.Verified_principal.t) post =
  Camavel.Gate.authorize
    ~reason:"Only the post author can publish this draft."
    (Policies.Post_policy.can_publish principal post)
```

See also [Policies and security](/guide/policies-and-security) and [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage).
