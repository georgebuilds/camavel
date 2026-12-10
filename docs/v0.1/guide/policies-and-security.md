---
title: Policies and security
description: "Access-indexed GADT route guards, pure Camavel.Gate resource policies, service-layer rechecks, Trusted_proxy CIDR resolution, CSRF/CSP/HSTS defaults, Stripe-style webhook signature verification, body caps, and Error_boundary scrubbing."
---

# Policies and security

Camavel enforces authorization and browser edge security across four cooperating layers: compile-time route access witnesses, pure offline resource policies re-evaluated inside database transactions, spoof-proof reverse-proxy CIDR parsing, and hardened browser headers with production error scrubbing.

## Access-indexed GADT route guards

Every route descriptor declared in `starter/shared/web_paths.ml` and `starter/shared/api_paths.ml` carries a phantom `Camavel_shared.Route.Auth.level` witness:

- `Route.Auth.Public`: bound with `Router.public`; handler receives `env -> params -> Request.t -> Response.t`.
- `Route.Auth.Authenticated`: bound with `Router.authenticated`; handler statically receives `Camavel_http.Session.Principal.t`.
- `Route.Auth.Verified`: bound with `Router.verified`; handler statically receives `Camavel_http.Session.Verified_principal.t` (which can only be constructed from a principal whose `email_verified_at` is `Some _`).

Attempting to mount an authenticated or verified route on a weaker router constructor fails OCaml typechecking at compile time:

```ocaml check compile-fail
(* expect-error: Type Camavel_shared.Route.Auth.authenticated is not compatible with type Camavel_shared.Route.Auth.public *)
let _downgraded_route =
  Camavel_http.Router.public Starter_shared.Web_paths.posts_edit
    (fun () _post_id _req -> Camavel_http.Response.empty Camavel_http.Status.ok)
```

At runtime, `Router.Web.dispatch` and `Router.Api.dispatch` enforce the static witnesses cleanly by route group:

- **Web / Inertia (`Router.Web`):** Unauthenticated visits to `authenticated` or `verified` routes save a sanitized same-origin relative target under `Router.Web.intended_url_session_key` (`"auth.intended_url"`) on `GET` requests (rejecting `//evil.example`, backslashes, control bytes, auth routes, and `/_dev/`) and redirect to `/login` (`302` / `303` with `Vary: X-Inertia`). Unverified principals hitting `verified` routes receive HTTP `403` with `X-Camavel-Auth-Reason: email_unverified`.
- **JSON API (`Router.Api`):** Unauthenticated visits receive HTTP `401 Unauthorized` (`{"error":"unauthenticated","message":"Authentication required."}`); unverified principals on `verified` routes receive HTTP `403 Forbidden` (`{"error":"email_unverified","message":"Email address verification is required."}`).

## Pure resource policies (`Camavel.Gate`)

`Camavel.Gate` models object-level authorization as pure, synchronous OCaml functions with zero Eio or database dependencies:

- `type decision = Allow | Deny of string`
- Combinators: `Gate.allow`, `Gate.deny`, `Gate.allow_if`, `Gate.deny_if`, `Gate.all`, `Gate.any`, `Gate.is_allowed`, `Gate.is_denied`
- Translators: `Gate.authorize : decision -> (unit, Gate.Error.t) result`, `Gate.authorize_exn : decision -> unit` (raising `Gate.Forbidden` caught by `Error_boundary.wrap`), and `Gate.to_response` (emitting HTTP `403` JSON for API routes or an escaped `Camavel_html` `403` response with `Cache-Control: no-store, private` for browser routes).

The starter application ships two pure policy modules under `starter/app/policies/`:

- `Starter_app.Policies.Post_policy` (`view`, `create`, `update`, `publish`, `delete`, `can_edit`): enforces team boundaries, draft privacy, author ownership, and static `Verified_principal.t` publication checks.
- `Starter_app.Policies.Attachment_policy` (`upload`, `view_list`, `download`, `delete`): enforces workspace team isolation, draft-post privacy, and `Private` versus `Team` visibility rules across post authors, uploaders, and team members.

Generate new policy `.mli`/`.ml` pairs with `camavel make:policy Comment --json`.

```ocaml check
let check_post_and_attachment_policies
    ~(verified : Camavel_http.Session.Verified_principal.t)
    ~(active_team : Starter_shared.Ids.Team_slug.t)
    ~(post : Starter_app.Domain.Posts.post)
    ~(attachment_id : Starter_shared.Ids.Attachment_id.t)
    ~(uploaded_by : Starter_shared.Ids.User_id.t option) =
  let principal = Camavel_http.Session.Verified_principal.to_principal verified in
  let publish_decision =
    Starter_app.Policies.Post_policy.publish ~verified ~active_team post
  in
  let subj =
    Starter_app.Policies.Attachment_policy.subject_of_post ~post ~attachment_id
      ~uploaded_by ~visibility:Starter_app.Policies.Attachment_policy.Private
  in
  let download_decision =
    Starter_app.Policies.Attachment_policy.download ~principal:(Some principal)
      ~active_team subj
  in
  Camavel.Gate.authorize (Camavel.Gate.all [ publish_decision; download_decision ])
```

## Service-layer permission rechecks

Route guards and controller checks protect HTTP entry points, while domain services protect every caller including CLI tasks and background workers. `Starter_app.Services.Publishing_service` (`update_post`, `publish_post`, `delete_post`, `delete_post_with_storage`) loads the fresh `posts` row inside `Camavel_db.Tx.transaction` and re-evaluates `Camavel.Gate.authorize (Post_policy.* ...)` before executing any `UPDATE`, `DELETE`, or `Jobs.enqueue` statement. If authorization denies the request, the transaction rolls back cleanly with ``Error (`Forbidden err)`` and zero side effects.

## CIDR trusted proxies (`Trusted_proxy`)

`Camavel_http.Trusted_proxy` defaults to `Trusted_proxy.none`, trusting zero proxies until configured explicitly via `TRUSTED_PROXIES`:

```sh
TRUSTED_PROXIES="10.0.0.0/8,2001:db8:1::/48,unix"
```

Built on `ipaddr`, `Trusted_proxy.parse_csv` accepts IPv4 CIDRs, bare IPv4 hosts (normalized to `/32`), IPv6 CIDRs, bare IPv6 hosts (`/128`), and `"unix"` for local Unix domain sockets:

- When the immediate socket peer is not matched by the ruleset, `Trusted_proxy.resolve` ignores every `X-Forwarded-*` header completely and returns the raw peer IP with `scheme = Http`.
- When the immediate peer is trusted, `Trusted_proxy.resolve` normalizes IPv4-mapped IPv6 peers (`::ffff:0:0/96`), scans `X-Forwarded-For` right-to-left skipping trusted proxies until it reaches the first untrusted client IP, and reads `X-Forwarded-Proto` from the rightmost trusted value.

## Cookie, CSRF, Origin, and CSP defaults

Camavel pairs cookie hardening with browser-native CSRF and header policies:

- **Cookies:** Session cookies carry `HttpOnly; SameSite=Lax; Path=/`, plus `Secure` automatically when `APP_ENV=production` (or `APP_SECURE_COOKIES=true`).
- **Defense-in-depth CSRF (`Camavel_http.Csrf`):** On `POST`, `PUT`, `PATCH`, `DELETE`, and `QUERY`, `Csrf.verify` rejects `Sec-Fetch-Site: cross-site`, validates normalized `Origin` (rejecting `"null"`, userinfo, and paths) or `Referer` against `ALLOWED_ORIGINS`, and compares 32-byte SHA-256 digests with `Eqaf.equal`, returning HTTP `419` on failure across Web and session-authenticated `/api/*` routes. Stateless routes without session principals may opt out explicitly via `~csrf_policy:Csrf.Exempt_stateless`.
- **Browser security headers (`Camavel_http.Security.Headers_policy`):**
  - Default production `Content-Security-Policy`: `default-src 'self'; base-uri 'self'; frame-ancestors 'none'; form-action 'self'; object-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data: blob:; font-src 'self'; connect-src 'self'`. Because Inertia v3 embeds page JSON in `<script type="application/json" data-page="app">` rather than executable inline scripts, production CSP requires zero `'unsafe-inline'` directives.
  - `X-Content-Type-Options: nosniff`, `Referrer-Policy: strict-origin-when-cross-origin`, `X-Frame-Options: DENY`.
  - Authenticated `Set-Cookie` responses enforce private non-cacheable headers, while fingerprinted `/build/*` assets preserve `public, max-age=31536000, immutable`.
  - `Strict-Transport-Security` (`HSTS_MAX_AGE_SECONDS`, default `31536000` in production, `0` in dev/test) emits strictly when `Trusted_proxy.is_https req` holds.

## Inbound webhook signatures (`Camavel_http.Webhook_sig`)

`Camavel_http.Webhook_sig` verifies Stripe-style timestamped HMAC signatures before a handler decodes a provider payload. A header such as `Stripe-Signature: t=1700000000,v1=9fcf72ec...` authenticates the exact bytes `"<timestamp>.<raw-body>"` with HMAC-SHA256 using the provider's configured webhook secret directly. Unlike `Signed_url`, the secret does not pass through HKDF subkey derivation because the HMAC input and key must match the provider's protocol.

- **Timestamp tolerance:** The default window is `300` seconds on either side of `~now`, inclusive. Pass `~tolerance_s` to widen or narrow it, or `~now` in tests. Timestamps before the window return `` `Stale_timestamp `` and timestamps after it return `` `Future_timestamp ``, both carrying `{ timestamp; now; tolerance_s }` details.
- **Multiple signatures:** One or more `v1` values are accepted when any matches. Unknown scheme keys such as `v0` are ignored. Digest comparison uses raw 32-byte values with `Eqaf.equal` and every supplied digest is compared.
- **Typed failures:** `` `Missing_header `` and `` `Malformed_header `` identify absent headers, duplicate or non-canonical timestamps, missing `v1` values, and non-hex digests; map them and both timestamp variants to `400 Bad Request`, and `` `Invalid_signature `` to `401 Unauthorized`.
- **Raw body first:** Verify before parsing JSON or form data. `verify_request` reads the buffered request body through `Camavel_http.Request.body`, so the signed bytes stay byte-for-byte identical.

```ocaml check
let handle_stripe_webhook ~(secret : Camavel_http.Secret.t)
    (req : Camavel_http.Request.t) =
  match Camavel_http.Webhook_sig.verify_request ~secret req with
  | Ok () -> Camavel_http.Response.text Camavel_http.Status.ok "ok"
  | Error (`Missing_header | `Malformed_header) ->
      Camavel_http.Response.text Camavel_http.Status.bad_request
        "invalid signature"
  | Error (`Stale_timestamp _ | `Future_timestamp _) ->
      Camavel_http.Response.text Camavel_http.Status.bad_request
        "timestamp outside tolerance"
  | Error `Invalid_signature ->
      Camavel_http.Response.text Camavel_http.Status.unauthorized
        "invalid signature"

let fake_stripe_header ~(secret : Camavel_http.Secret.t) ~timestamp body =
  Camavel_http.Webhook_sig.sign ~secret ~timestamp ~body
```

`Webhook_sig.sign` and `Webhook_sig.signature_hex` produce fixtures for tests and local development. For a custom provider header, pass `~header_name:"X-Webhook-Signature"` to `verify_request`.

## Purpose-scoped field encryption (`Camavel.Crypto.Field_aead`)

`Camavel.Crypto.Field_aead` encrypts sensitive database columns (such as TOTP secrets or third-party credentials) at rest using IETF ChaCha20-Poly1305 without adding any third-party dependencies:

- **HKDF-SHA256 purpose separation:** `Field_aead.create ~app_key ?previous_keys ~purpose ()` derives independent 256-bit ChaCha20-Poly1305 subkeys scoped to `"camavel.crypto.field_aead.v1:" ^ purpose`, so ciphertexts minted for one column cannot decrypt under another purpose.
- **Record-scoped AAD binding:** Passing `~aad` (such as a serialized user ID) binds the Poly1305 authentication tag to both `purpose` and the owning record, blocking ciphertext transplant attacks across rows.
- **Zero-downtime key rotation:** `Field_aead.encrypt` always seals with the primary key and a fresh 96-bit CSPRNG nonce (`"v1.<base64url>"`). `Field_aead.decrypt` and `Field_aead.decrypt_with_info` try the primary key first and fall back through `previous_keys` in order, reporting `decrypted_with_previous_key = true` when a retired key succeeded so callers can re-encrypt lazily.

```ocaml check
let rotate_sensitive_column
    ~(primary_key : Camavel.Secret.t)
    ~(retired_key : Camavel.Secret.t)
    ~(user_id : string)
    ~(ciphertext : string) =
  let cipher =
    Camavel.Crypto.Field_aead.create ~app_key:primary_key
      ~previous_keys:[ retired_key ] ~purpose:"users.two_factor_secret" ()
  in
  match Camavel.Crypto.Field_aead.decrypt_with_info cipher ~aad:user_id ciphertext with
  | Error err -> Error (Camavel.Crypto.Field_aead.error_to_string err)
  | Ok { plaintext; decrypted_with_previous_key } ->
      let next_ciphertext =
        if decrypted_with_previous_key then
          Some (Camavel.Crypto.Field_aead.encrypt cipher ~aad:user_id plaintext)
        else None
      in
      Ok (plaintext, next_ciphertext)
```

## Body caps and `Error_boundary` scrubbing

- **Per-route body caps:** `Router` enforces per-route `~max_body_bytes` (for example `16_384` on auth endpoints, `65_536` on post writes, and upload limits on attachment endpoints) and global `MAX_BODY_BYTES` (`1_048_576`). Oversize `Content-Length` headers fail before reading body bytes, and oversize chunked streams abort early with HTTP `413 Content Too Large` and `Connection: close`.
- **Secret exclusion and leak guard:** `Camavel.Secret.t` and `Camavel_db.Database_url.t` cannot enter `Camavel_shared.Contract.t` at compile time. In `development` and `test`, `Error_boundary.leak_guard_of_config` enables `Security.Response_leak_guard` to raise immediately if any encoding of `APP_KEY` or database password ever appears in a response body or header.
- **Production `Error_boundary.wrap`:** Re-raises `Eio.Cancel.Cancelled` untouched, maps `Gate.Forbidden` to `403`, `Payload_too_large` to `413`, and `Record_not_found` to `404`. All unexpected exceptions capture the OCaml backtrace immediately, mint a CSPRNG `errorRef` (`err_<32-hex>` in `X-Error-Ref`), inherit the active `correlationId` (`X-Request-Id`), emit a recursively scrubbed NDJSON log via `Camavel.Telemetry.Redactor` (redacting secrets, `Cookie`/`Authorization`/`X-CSRF-Token` headers, URI credentials, and raw SQL), and return strictly `{"error":"internal_server_error","errorRef":"...","correlationId":"..."}` (or a safe static HTML `500` page) in `APP_ENV=production`.
- **Registered redaction patterns:** `Camavel.Telemetry.Redactor.add_pattern` and `with_patterns` register Perl-compatible regular expressions whose matches are replaced with `<REDACTED>` in free text, exception messages, headers, and JSON strings. This covers credentials whose shape is recognizable but whose literal value is not known in advance, such as a personal access token embedded in an error string. The package registers its token prefix and length pattern at startup.

```ocaml check
let build_security_stack (cfg : Camavel.Config.t) =
  let proxies =
    match Camavel_http.Trusted_proxy.parse_csv "10.0.0.0/8,2001:db8::/32,unix" with
    | Ok tp -> tp
    | Error _ -> Camavel_http.Trusted_proxy.none
  in
  let headers =
    Camavel_http.Security.Headers_policy.default
      ?csp_override:cfg.csp_override
      ~hsts_max_age_s:cfg.hsts_max_age_s ()
  in
  let scrubber = Camavel.Error_boundary.make_scrubber cfg in
  let leak_guard = Camavel.Error_boundary.leak_guard_of_config cfg in
  let sec_cfg : Camavel_http.Security.config =
    {
      trusted_proxies = proxies;
      headers;
      default_max_body_bytes = cfg.max_body_bytes;
      leak_guard;
    }
  in
  (Camavel_http.Security.middleware sec_cfg, scrubber)
```

Continue with [Chapter 4: Policies and browser security](/v0.1/tutorial/04-policies-and-security) and [Environment variables](/v0.1/reference/configuration).
