---
title: OAuth 2.0 and OIDC social login
description: "Use the official optional camavel_socialite opam package for OAuth 2.0 + S256 PKCE social login over Camavel_http.Client, or camavel_driver_oauth for local JWKS ID-token verification and SQL account linking."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
</script>

# OAuth 2.0 and OIDC social login

Camavel offers two opt-in MIT packages for OAuth 2.0 and OpenID Connect social login. Neither package is bundled into core `camavel`, so applications that do not use OAuth do not pull in social login code or dependencies:

- **`camavel_socialite` (official optional package under `packages/camavel_socialite/`):** Lightweight OAuth 2.0 Authorization Code with RFC 7636 S256 PKCE, session-bound CSRF state, Google OIDC and GitHub OAuth presets, and custom provider extensibility built directly on `Camavel_http.Client` and `Camavel_http.Session` with zero new third-party opam dependencies and deterministic `Camavel_http.Client.Fake` testing.
- **`camavel_driver_oauth` (isolated driver overlay under `drivers/oauth/`):** Adds pure-OCaml JWKS asymmetric signature verification (`RS256`, `ES256`, `ES384`, `EdDSA`), OIDC Discovery, and takeover-safe `oauth_identities` SQL account linking over `Camavel_db`.

## Official optional package (`camavel_socialite`)

Add `camavel_socialite` explicitly to your application's `dune-project` and `dune` `(libraries ...)` stanza when you need OAuth 2.0 social login. Because `camavel_socialite` depends only on `camavel_http` and packages already locked in `camavel.opam.locked`, it adds zero new third-party opam dependencies while keeping core `camavel` and starter apps completely free of OAuth code.

- **Session-bound CSPRNG state and S256 PKCE:** `Camavel_socialite.redirect` and `Camavel_socialite.authorization_url` generate a 256-bit CSPRNG `state`, RFC 7636 S256 `code_verifier`/`code_challenge` (and OIDC `nonce` for Google), sanitize any `redirect_to` target against open redirects, persist the pending state in `Camavel_http.Session.t`, and emit `302 Found` with `Cache-Control: no-store, private`.
- **Single-use callback consumption and exchange:** `Camavel_socialite.handle_callback` (or the composable `verify_callback` / `exchange_code` / `fetch_user` steps) removes pending state from the session before making any outbound HTTP request, verifies provider ID, TTL window, and constant-time `Eqaf.equal` state equality, exchanges `code` + `code_verifier` via `Camavel_http.Client.post_form`, and fetches normalized `Camavel_socialite.User.t` profile claims via `Camavel_http.Client.get ~bearer_token`.
- **Built-in presets and custom providers:** Use `Provider.google` (Google OIDC userinfo), `Provider.github` (GitHub `/user` plus `/user/emails` verified primary email lookup), or `Provider.custom` (supporting both `Form_body` and `Basic_auth` token authentication, `Custom_parser`, and `Custom_fetcher`).
- **Deterministic testing with `Camavel_http.Client.Fake`:** Inject `Camavel_http.Client.Fake.client fake` in tests to stub token and userinfo endpoints without network I/O, or wire `Camavel_http.Client.make ~net ~clock ~https:(Camavel_driver_tls.https_wrapper ()) ()` in production.

```ocaml check
let google_socialite_with_fake () =
  let fake = Camavel_http.Client.Fake.make () in
  let secret =
    match Camavel_http.Secret.of_nonempty_token "google-client-secret" with
    | Ok s -> s
    | Error `Empty -> failwith "empty secret"
  in
  let provider =
    match
      Camavel_socialite.Provider.google
        ~client_id:"google-client-id"
        ~client_secret:secret
        ~redirect_uri:
          (Uri.of_string "https://app.example.test/auth/google/callback")
        ()
    with
    | Ok p -> p
    | Error msg -> failwith msg
  in
  let socialite =
    Camavel_socialite.create
      ~client:(Camavel_http.Client.Fake.client fake)
      provider
  in
  (fake, socialite)
```

Browse the full `camavel_socialite` signatures in the <a :href="withBase('/api/camavel_socialite/index.html')" target="_self"><code>camavel_socialite</code> API reference</a>.

## Isolated JWKS and account-linking driver (`camavel_driver_oauth`)

`camavel_driver_oauth` is an isolated MIT driver overlay under `drivers/oauth/` implementing OAuth 2.0 Authorization Code with PKCE S256, OpenID Connect Discovery, pure-OCaml JWKS signature verification (`RS256`, `ES256`, `ES384`, and `EdDSA`), and takeover-safe account linking over `Camavel_db` and `Camavel_http.Session`. It does not depend on OpenSSL, C JWT bindings, or server PPXs, and does not modify the default starter migrations.

## Install and opt-in migration (`camavel_driver_oauth`)

Build and test the overlay with `dune-workspace.drivers`:

```bash
dune build @install
OCAMLPATH="$PWD/_build/install/default/lib" dune build \
  --workspace "$PWD/dune-workspace.drivers" --root drivers @all @runtest
```

The default starter migrations (`starter/database/migrations/0001` through `0008`) stay untouched. Applications that enable social login opt into the dual-dialect `oauth_identities` table (`drivers/oauth/migrations/0001_create_oauth_identities.sql` and `.sqlite.sql`), or pass `Oauth_identities.Migration.source ~directory:"drivers/oauth/migrations"` to `Camavel_migrations`:

```sql
CREATE TABLE IF NOT EXISTS oauth_identities (
    id TEXT PRIMARY KEY,
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    provider TEXT NOT NULL,
    provider_user_id TEXT NOT NULL,
    email TEXT,
    linked_at TEXT NOT NULL,
    CONSTRAINT uq_oauth_provider_subject UNIQUE (provider, provider_user_id),
    CONSTRAINT uq_oauth_user_provider UNIQUE (user_id, provider)
);
```

## Provider configuration

Built-in presets cover GitHub, Google, and any standards-compliant OpenID Connect issuer via `Provider.oidc_discover`. All `client_secret` values and exchanged tokens use `Camavel.Secret.t` and redact to `<REDACTED>`. In production, every provider endpoint requires `https://` unless `~allow_insecure_http_for_tests:true` is explicitly set in tests.

```ocaml
open Camavel_driver_oauth

let configure_providers () =
  let secret s =
    match Camavel.Secret.of_nonempty_token s with
    | Ok tok -> tok
    | Error `Empty -> failwith "empty secret"
  in
  let github =
    Provider.github
      ~client_id:"gh-client-id"
      ~client_secret:(secret "gh-client-secret")
      ~redirect_uri:(Uri.of_string "https://app.example.com/auth/github/callback")
      ()
  in
  let google =
    Provider.google
      ~client_id:"google-client-id"
      ~client_secret:(secret "google-client-secret")
      ~redirect_uri:(Uri.of_string "https://app.example.com/auth/google/callback")
      ()
  in
  match (github, google) with
  | Ok gh, Ok gg ->
      let redacted = Format.asprintf "%a" Provider.pp_config gh in
      assert (not (String.contains redacted 's'));
      Ok (gh, gg)
  | Error e, _ | _, Error e -> Error e
```

## Authorization, callback, and takeover-safe linking

1. **Begin authorization:** `Oauth_client.begin_authorization` generates a fresh PKCE S256 verifier/challenge, high-entropy `state`, and OIDC `nonce`, persists them in the browser session with a bounded TTL, sanitizes any `redirect_to` target against open redirects, and returns `302 Found` with `Cache-Control: no-store, private`.
2. **Complete callback:** `Oauth_client.complete_callback` removes the pending state from the session **before** making any outbound HTTP token exchange (preventing replay), checks TTL and constant-time `Eqaf.equal` state equality, exchanges `code` + `code_verifier`, and verifies the OIDC ID token signature against the provider JWKS (checking `alg`, `iss`, `aud`, `exp`, `iat`, `nbf`, and `nonce`) or fetches GitHub's verified primary email.
3. **Resolve and sign in:** `Oauth_identities.resolve_and_sign_in` runs inside `Camavel_db.Tx`, rotates the session and CSRF token (`Session.regenerate ~rotate_csrf:true`), and enforces strict anti-takeover rules:
   - Existing `(provider, provider_user_id)` rows sign directly into the linked user.
   - `Link_existing_account` requires an authenticated session principal and rejects unauthenticated callbacks with `Session_required` rather than falling through to login or registration.
   - `Require_explicit_link` (default) refuses to auto-merge an unauthenticated social login onto an existing local email account (`Account_exists_requires_login_to_link`).
   - `Auto_link_verified_only` links an existing local user **only** when both `profile.email_verified = true` and `users.email_verified_at` is non-null. Unverified emails are always rejected (`Unverified_email_link_blocked`).
   - Newly provisioned social-only accounts store `Oauth_identities.locked_oauth_password_sentinel` (`"!oauth_locked"`) in `users.password_hash`, which `Camavel.Auth.Password.verify` always rejects until the user completes a password reset.

```ocaml
open Camavel_driver_oauth

let handle_oauth_callback ~net ~clock ~pool ~session ~new_user_id ~new_identity_id
    (cfg : Provider.config) (req : Camavel_http.Request.t) =
  let client = Oauth_client.create ~net ~clock cfg in
  match Oauth_client.complete_callback client ~session req with
  | Error err -> Error (Format.asprintf "%a" Oauth_client.pp_error err)
  | Ok (profile, mode, _redirect_to) -> (
      match
        Oauth_identities.resolve_and_sign_in
          ~pool
          ~clock
          ~session
          ~policy:Oauth_identities.Auto_link_verified_only
          ~allow_registration:true
          ~new_user_id
          ~new_identity_id
          ~mode
          profile
      with
      | Ok outcome -> Ok outcome
      | Error err -> Error (Format.asprintf "%a" Oauth_identities.pp_link_error err))
```

Session rotation and secret redaction rely directly on the core `Camavel_http.Session` and `Camavel.Secret` primitives:

```ocaml check
let rotate_session_after_social_login (session : Camavel_http.Session.t)
    (principal : Camavel_http.Session.Principal.t) =
  Camavel_http.Session.regenerate ~rotate_csrf:true session;
  Camavel_http.Session.set_principal session (Some principal)
```

## Pure-OCaml JWKS verification

`Jwk_verify` verifies `RS256` (`mirage-crypto-pk` RSA PKCS#1 v1.5 + SHA-256), `ES256` (`mirage-crypto-ec` P-256 ECDSA + SHA-256), `ES384` (`mirage-crypto-ec` P-384 ECDSA + SHA-384), and `EdDSA` (`mirage-crypto-ec` Ed25519) purely in OCaml. It rejects `"alg":"none"`, HMAC confusion (`HS256`/`HS384`/`HS512`) against asymmetric JWKS keys, expired or not-yet-valid tokens outside clock skew, audience/issuer/nonce mismatches, and fetches the JWKS again when a token has an unknown `kid` (at most once per callback).

The provider chooses the ID token algorithm, so you do not configure it. `ES384` is available from Camavel 0.4.0. The token `alg`, the key type, the curve, and the key's own `alg` must agree. For example, `ES384` requires a P-384 key, and a signature must be the 96-byte `r || s` form that JWS defines, not DER. P-384 keys that are malformed or declare another algorithm are skipped, so the provider's other keys stay available.

Browse the full module signatures in the <a :href="withBase('/api/camavel_driver_oauth/index.html')" target="_self"><code>camavel_driver_oauth</code> API reference</a>.
