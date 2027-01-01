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
- **`camavel_driver_oauth` (isolated driver overlay under `drivers/oauth/`):** Adds pure-OCaml JWKS asymmetric signature verification (`RS256`, `ES256`, `EdDSA`, and from 0.4.0 `ES384` and `PS256`), OIDC Discovery, and takeover-safe `oauth_identities` SQL account linking over `Camavel_db`.

## Official optional package (`camavel_socialite`)

Add `camavel_socialite` explicitly to your application's `dune-project` and `dune` `(libraries ...)` stanza when you need OAuth 2.0 social login. Because `camavel_socialite` depends only on `camavel_http` and packages already locked in `camavel.opam.locked`, it does not install any other third-party opam package while keeping core `camavel` and starter apps completely free of OAuth code.

- **Session-bound CSPRNG state and S256 PKCE:** `Camavel_socialite.redirect` and `Camavel_socialite.authorization_url` generate a 256-bit CSPRNG `state`, RFC 7636 S256 `code_verifier`/`code_challenge` (and OIDC `nonce` for Google), sanitize any `redirect_to` target against open redirects, persist the pending state in `Camavel_http.Session.t`, and emit `302 Found` with `Cache-Control: no-store, private`.
- **Single-use callback consumption and exchange:** `Camavel_socialite.handle_callback` (or the composable `verify_callback` / `exchange_code` / `fetch_user` steps) removes pending state from the session before making any outbound HTTP request, verifies provider ID, TTL window, and constant-time `Eqaf.equal` state equality, exchanges `code` + `code_verifier` via `Camavel_http.Client.post_form`, and fetches normalized `Camavel_socialite.User.t` profile claims via `Camavel_http.Client.get ~bearer_token`.
- **Exact user IDs (from 0.4.0):** `provider_user_id` is the provider's value, unchanged. A value that is empty or only whitespace is refused. When a `Standard_oidc` provider also sends an ID token, the `sub` of both must be equal. Otherwise, or when Camavel cannot read a single string `sub` from the ID token, the result is `Userinfo_failed`. The signature of this ID token is not verified, and results of `Custom_parser` and `Custom_fetcher` are not compared.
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

`camavel_driver_oauth` is an isolated MIT driver overlay under `drivers/oauth/` implementing OAuth 2.0 Authorization Code with PKCE S256, OpenID Connect Discovery, pure-OCaml JWKS signature verification (`RS256`, `ES256`, `EdDSA`, and from 0.4.0 `ES384` and `PS256`), and takeover-safe account linking over `Camavel_db` and `Camavel_http.Session`. It does not depend on OpenSSL, C JWT bindings, or server PPXs, and does not modify the default starter migrations.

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
      assert (not (String.includes ~affix:"gh-client-secret" redacted));
      Ok (gh, gg)
  | Error e, _ | _, Error e -> Error e
```

### Subjects are compared exactly

From 0.4.0, Camavel uses the subject (`provider_user_id`) exactly as the provider sends it, from an ID token and from a `userinfo_endpoint`. Earlier releases removed spaces and line breaks at the start and end of a value from a `userinfo_endpoint`, so two users of the provider could reach one account.

- An empty subject, or one that is only whitespace, is refused.
- A subject that starts or ends with whitespace is accepted and logged as a warning. The warning names the provider and does not contain the subject. Look for the event `oauth.subject_outer_whitespace` (`camavel_driver_oauth`) or the component `camavel.socialite`.

`camavel_socialite` does not verify ID tokens, but with `Standard_oidc` it compares the subject of the `userinfo_endpoint` with the ID token when the provider sends one:

- Both must have one `sub`, and both values must be the same string. A repeated `sub` is refused, also without an ID token.
- An `id_token` that is empty, `null`, or not a string is refused, and so is one from which Camavel cannot read a single string `sub`. A missing one is accepted, and the user then comes from the `userinfo_endpoint` alone.
- Without an ID token, a `sub` that is a whole number is accepted. OpenID Connect requires a string, so this is only for compatibility with providers that do not follow it. GitHub IDs are whole numbers and do not change.
- `Custom_parser` and `Custom_fetcher` results are not compared.

Ask the provider to correct subjects with outer whitespace. If the person had an account before the upgrade, see [Subject identifiers](/v0.4/guide/correct-social-accounts#subject-identifiers).

### Give each provider its own name

Accounts are found by the provider name (`provider_id`) and the subject. A subject is unique only at its own provider, so two providers with the same name could open the same account. From 0.4.0, Camavel refuses this where it can detect it:

- `Provider.oidc_discover` returns an error for the names `google` and `github`, which belong to the built-in providers. `Camavel_socialite.Provider.custom` does the same.
- `Oauth_client.create` raises `Invalid_argument` when the process already used the name for another provider. It compares the issuer, or the `userinfo_endpoint` and the `token_endpoint` when the configuration does not use ID tokens. It also refuses a record that gives `google` or `github` to another provider.
- `Camavel_socialite.create` compares the `userinfo_endpoint` and the `token_endpoint`. Two token services can share one `userinfo_endpoint`, so they need two names.

Create all clients when the application starts, so that it stops there and not during a sign-in. You can create several clients with one name for the same provider. If each of your customers has an own provider, give each one its own name, also when they use separate databases.

Camavel cannot detect these cases, so check them yourself:

- You change the issuer behind an existing name. The stored accounts then belong to the earlier provider. Use a new name instead.
- Two applications or processes share one database and use one name for different providers.
- One application uses a name in `camavel_socialite` and in `camavel_driver_oauth` for different providers.
- A `Custom_fetcher` reads users from another place than the `userinfo_endpoint` of its provider.
- A provider on `localhost`, `127.0.0.1`, or `::1` uses plain `http`, which needs `allow_insecure_http_for_tests`. Test suites often start local providers with the same name, so the comparison leaves these out. A local callback address alone does not turn the check off.

The names are remembered only until the process ends. After a restart, Camavel accepts a name for a different provider, but the stored accounts still belong to the earlier one. Before you use a name for another provider, follow [the steps on the upgrade page](/v0.4/guide/correct-social-accounts#provider-names).

## Authorization, callback, and takeover-safe linking

1. **Begin authorization:** `Oauth_client.begin_authorization` generates a fresh PKCE S256 verifier/challenge, high-entropy `state`, and OIDC `nonce`, persists them in the browser session with a bounded TTL, sanitizes any `redirect_to` target against open redirects, and returns `302 Found` with `Cache-Control: no-store, private`.
2. **Complete callback:** `Oauth_client.complete_callback` removes the pending state from the session **before** making any outbound HTTP token exchange (preventing replay), checks TTL and constant-time `Eqaf.equal` state equality, exchanges `code` + `code_verifier`, and verifies the OIDC ID token signature against the provider JWKS (checking `alg`, `iss`, `aud`, `exp`, `iat`, `nbf`, and `nonce`) or fetches GitHub's verified primary email.
3. **Resolve and sign in:** `Oauth_identities.resolve_and_sign_in` runs inside `Camavel_db.Tx`, rotates the session and CSRF token (`Session.regenerate ~rotate_csrf:true`), and enforces strict anti-takeover rules:
   - Existing `(provider, provider_user_id)` rows sign directly into the linked user.
   - `Link_existing_account` requires an authenticated session principal and rejects unauthenticated callbacks with `Session_required` rather than falling through to login or registration.
   - `Require_explicit_link` (default) refuses to auto-merge an unauthenticated social login onto an existing local email account (`Account_exists_requires_login_to_link`).
   - `Auto_link_verified_only` links an existing local user **only** when both `profile.email_verified = true` and `users.email_verified_at` is non-null. Unverified emails are always rejected (`Unverified_email_link_blocked`). Do not use it while you [correct stored accounts](/v0.4/guide/correct-social-accounts#enable-a-disabled-account-again).
   - Newly provisioned social-only accounts store `Oauth_identities.locked_oauth_password_sentinel` (`"!oauth_locked"`) in `users.password_hash`, which `Camavel.Auth.Password.verify` always rejects until the user completes a password reset.

```ocaml
open Camavel_driver_oauth

(* Create the client once for each provider when the application starts, with
   [Oauth_client.create ~net ~clock ~https config]. It holds the key cache. *)
let handle_oauth_callback ~clock ~pool ~session ~new_user_id ~new_identity_id
    (client : Oauth_client.t) (req : Camavel_http.Request.t) =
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

`Jwk_verify` verifies `RS256` (`mirage-crypto-pk` RSA PKCS#1 v1.5 + SHA-256), `ES256` (`mirage-crypto-ec` P-256 ECDSA + SHA-256), `ES384` (from 0.4.0, `mirage-crypto-ec` P-384 ECDSA + SHA-384), `PS256` (from 0.4.0, `mirage-crypto-pk` RSA-PSS + SHA-256), and `EdDSA` (`mirage-crypto-ec` Ed25519) purely in OCaml. It rejects `"alg":"none"`, HMAC confusion (`HS256`/`HS384`/`HS512`) against asymmetric JWKS keys, expired or not-yet-valid tokens outside clock skew, audience/issuer/nonce mismatches, and requests the JWKS again when a token has a new `kid` (from 0.4.0, at most once in 30 seconds for each client).

If a provider signs with a new key before it publishes that key, sign-in can fail for up to about 30 seconds after the key is published. The next sign-in after that time requests the keys again. Providers avoid this when they publish a new key before they use it.

Camavel caches the provider's keys for 5 minutes. Time during which the server is suspended counts, and setting the system clock back does not extend the 5 minutes. One case remains on Linux: when the server is suspended and its clock is also set back by a similar or larger amount, the time in suspend does not count, so a key that the provider removed can stay trusted for longer.

Each HTTP request to the provider has a 10-second timer. It is not a hard limit, because a DNS lookup cannot be interrupted. A slow lookup can hold a sign-in, or the shutdown of the server, for longer.

The provider chooses the ID token algorithm. Camavel accepts `RS256`, `ES256`, `ES384`, and `EdDSA` by default, and `PS256` only when [a policy lists it](#accept-ps256). ML-DSA also needs [a verifier that you supply](#connect-an-ml-dsa-verifier). The token `alg`, the key type, the curve, and the key's own `alg` must agree. For example, `ES384` requires a P-384 key, and a signature must be the 96-byte `r || s` form that JWS defines, not DER.

From 0.4.0, a token or a key can name EdDSA with an Ed25519 key either `EdDSA` or `Ed25519`, the name that [RFC 9864](https://www.rfc-editor.org/rfc/rfc9864.html) introduces. Camavel treats both as the same algorithm, so a token can use one name and its key the other. `Jwk_verify.EdDSA` in a policy allows both names. Ed448 is not supported.

### Limit the algorithms of a provider

From 0.4.0, `Provider.google` and `Provider.oidc_discover` take an optional `~id_token_policy`. Use it when you know which algorithm a provider signs with:

```ocaml
open Camavel_driver_oauth

let es384_only =
  match Jwk_verify.Policy.of_algs [ Jwk_verify.ES384 ] with
  | Ok policy -> policy
  | Error `Empty -> failwith "empty policy"

let configure_idp ~net ~clock ~https ~client_secret =
  Provider.oidc_discover ~net ~clock ~https ~name:"idp"
    ~issuer:"https://idp.example.com"
    ~client_id:"client-id" ~client_secret
    ~redirect_uri:(Uri.of_string "https://app.example.com/auth/idp/callback")
    ~id_token_policy:es384_only ()
```

A token with another algorithm fails with `Id_token_verification_failed (Forbidden_algorithm _)` before Camavel requests the provider's keys. To limit a configuration from `Provider.decode_google`, replace its field: `{ config with id_token_policy }`.

Your policy only decides what Camavel accepts. The provider decides which algorithm it uses for your client, so check its settings as well.

- Sign-in stops when the provider changes to an algorithm that the policy does not list, so add the new algorithm before the provider changes.
- The algorithms that a discovery document advertises do not change the policy.
- An algorithm that a later Camavel release adds is not in `Policy.default` unless its changelog entry says so.
- GitHub sign-in does not use ID tokens, so the policy does not affect it.

### Trust another audience

The `aud` claim of an ID token lists the applications that the token is for. From 0.4.0, Camavel accepts a token only when `aud` contains your client ID and every other value is an audience that you trust, as [OpenID Connect Core](https://openid.net/specs/openid-connect-core-1_0.html#IDTokenValidation) requires. The list of trusted audiences is empty by default. Most providers put only your client ID in `aud`, and you do not need to change anything for them.

If your provider adds other audiences, such as an API that belongs to you, list them for that provider:

```ocaml
open Camavel_driver_oauth

let discover ~net ~clock ~https ~client_secret ~redirect_uri =
  Provider.oidc_discover ~net ~clock ~https ~name:"acme"
    ~issuer:"https://id.acme.example"
    ~client_id:"client-id"
    ~client_secret
    ~redirect_uri
    ~trusted_audiences:[ "https://api.example.com" ] ()
```

- `Provider.google` takes the same argument. `Provider.decode_google` reads `OAUTH_GOOGLE_TRUSTED_AUDIENCES`, for example `OAUTH_GOOGLE_TRUSTED_AUDIENCES=first-audience,second-audience`.
- For another provider, `Provider.decode_trusted_audiences ~key:"OAUTH_ACME_TRUSTED_AUDIENCES"` reads a variable with the same rules.
- A blank value, an empty entry, or a repeated entry is an error at startup. Remove the variable if you do not trust any other audience.
- The values are compared exactly, including upper and lower case. You do not need to list your own client ID.
- A token with several audiences must also have an `azp` claim with your client ID, as before.
- `OAUTH_GITHUB_TRUSTED_AUDIENCES` is an error, because GitHub sign-in does not use ID tokens.

Trust an audience only if you know who runs it. Every application in `aud` receives a token that is also valid for yours.

A refused token gives `Id_token_verification_failed Untrusted_audience`. The error does not contain the audience. Some other errors, such as `Audience_mismatch` and `Issuer_mismatch`, contain values from the token, so do not show them to users. To find it, look at the client settings of your provider, or decode a token of a test account.

`camavel_socialite` does not verify ID tokens. It reads the user from the `userinfo_endpoint`, so this setting does not exist there.

### Accept PS256

`PS256` is not in the default policy. A provider that signs with it needs a policy that lists it:

```ocaml
open Camavel_driver_oauth

let ps256_only =
  match Jwk_verify.Policy.of_algs [ Jwk_verify.PS256 ] with
  | Ok policy -> policy
  | Error `Empty -> failwith "empty policy"
```

Pass it as `~id_token_policy`, as in the example above.

`PS256` and `RS256` use the same kind of RSA key, but a signature for one is refused for the other. A key that declares an `alg` only verifies tokens with that algorithm: an `RS256` token that names a `PS256` key fails with `Id_token_verification_failed Invalid_signature`. The `PS256` salt must be 32 bytes, as RFC 7518 requires. `PS384` and `PS512` are not supported.

#### Change a provider from RS256 to PS256

[RFC 8725](https://www.rfc-editor.org/rfc/rfc8725.html#section-3.1) requires that a key is used with one algorithm only. When a policy allows both `RS256` and `PS256`, Camavel therefore uses each RSA key that can verify an ID token for exactly one of them. It does not use:

- an RSA key that does not declare an `alg`;
- an RSA key that the provider publishes for both algorithms, also when the two entries have different key IDs.

Only entries that can verify count. If the provider publishes the same RSA key a second time for the other algorithm, but marks that entry as unusable for verification, for example with `"use": "enc"` or with a `key_ops` that does not contain `verify`, the usable entry still works.

Sign-in fails with `Token_exchange_failed` and the reason when this leaves no usable key with the token's `kid`, or no usable signing key at all. If another usable key has the same `kid`, Camavel verifies the token with that key as usual.

To change the algorithm:

1. Let the provider publish a separate RSA key for `PS256`, with its own `kid` and `"alg": "PS256"`. The `RS256` key must declare `"alg": "RS256"`.
2. List both algorithms in the policy, and deploy it before the provider signs with `PS256`.
3. Remove `RS256` from the policy when the provider does not sign with it any more.

A policy with only one of the two algorithms does not have these requirements. The default policy is one of them, because it does not contain `PS256`.

### Connect an ML-DSA verifier

Camavel does not verify ML-DSA signatures itself. From 0.4.0, an application can connect an implementation for `ML-DSA-44`, `ML-DSA-65`, or `ML-DSA-87`, the algorithms that [RFC 9964](https://www.rfc-editor.org/rfc/rfc9964.html) defines for ID tokens. You only need this when your provider signs ID tokens with one of them.

::: danger
Camavel has not verified any ML-DSA implementation and does not recommend one. An implementation that accepts a forged signature lets an attacker sign in as any user of that provider. Camavel cannot detect this.
:::

Check these points before you connect an implementation:

- It had an independent security review, and the version that you install is the one that was reviewed.
- It passes the NIST ACVP and Wycheproof verification vectors for the parameter set that you use, including the invalid signatures. Run them yourself, on the platform that you deploy to.
- It implements the final FIPS 204, not an earlier Dilithium or draft version.
- It verifies pure ML-DSA with an empty context string. HashML-DSA and any other context are not valid for ID tokens.
- It returns `false` for an invalid signature, and your `verify` function passes that result on unchanged.
- Someone follows its security notices and can update it.

Then connect it, and list the algorithm in the provider's policy. Both are necessary:

```ocaml
open Camavel_driver_oauth

(* [verify_65] stands for the implementation that you checked. *)
let ml_dsa_65
    ~(verify_65 :
       context:string ->
       public_key:string ->
       signature:string ->
       string ->
       bool) =
  match
    Jwk_verify.External_verifier.make ~alg:"ML-DSA-65"
      ~verify:(fun ~public_key ~signature ~message ->
        verify_65 ~context:"" ~public_key ~signature message)
  with
  | Ok verifier -> verifier
  | Error (`Reserved_algorithm | `Unsupported_algorithm) ->
      failwith "not an ML-DSA algorithm"

let policy =
  match Jwk_verify.Policy.of_algs [ Jwk_verify.RS256; ML_DSA_65 ] with
  | Ok policy -> policy
  | Error `Empty -> failwith "empty policy"

(* [config] was made with [~id_token_policy:policy]. *)
let client ~net ~clock ~https ~verify_65 config =
  Oauth_client.create ~net ~clock ~https
    ~external_verifiers:[ ml_dsa_65 ~verify_65 ]
    config
```

- A verifier without a policy that lists its algorithm does not have an effect.
- When the configuration requires an ID token (`require_oidc_id_token`), `Oauth_client.create` raises `Invalid_argument` if the policy lists an ML-DSA algorithm that does not have exactly one verifier.
- If you call `Jwk_verify.verify_id_token` yourself, an ML-DSA token is `Forbidden_algorithm` unless the policy lists its algorithm and exactly one verifier is connected for it. Other tokens do not need a verifier.
- `External_verifier.make` refuses every other name, including `none`, `HS256`, and the algorithms that Camavel verifies itself. A connected verifier only gets tokens and keys of its own algorithm.

Your function does the complete FIPS 204 signature verification. That includes decoding the public key and the signature, and refusing those that FIPS 204 does not allow. Camavel checks the structure of the token and the key (type `AKP`), the matching `alg`, and the claims. It also checks these exact lengths before it calls your function:

| Algorithm | Public key | Signature |
|---|---|---|
| `ML-DSA-44` | 1312 bytes | 2420 bytes |
| `ML-DSA-65` | 1952 bytes | 3309 bytes |
| `ML-DSA-87` | 2592 bytes | 4627 bytes |

All other token, key, and claim checks on this page also apply. An exception from your function counts as an invalid signature, and Camavel does not report it, so log it in the function if you need it. Cancellation, `Out_of_memory`, `Stack_overflow`, and `Sys.Break` are raised again, because they do not say anything about the signature.

This only changes which ID token signatures an application can accept. It does not change TLS, sessions, or any other cryptography in Camavel, and a policy that also lists another algorithm still accepts that one.

We will review the available implementations and the plans of providers again by 2027-03-31.

### Tokens and keys that are refused

From 0.4.0, Camavel refuses a token when:

- its header has a `crit` member. Camavel does not implement any critical extension, so every value is refused, including an empty list.
- its `kid` is not a string.
- its header or its payload repeats a JSON member. Only top-level members are checked. If your application reads custom claims that contain objects, from `Jwk_verify.verified_claims.raw`, check those objects for repeated members yourself.

It does not use a provider key that:

- is malformed or repeats a JSON member;
- is an RSA key shorter than 2048 bits;
- has a `use` other than `sig`;
- has a `key_ops` that is not a list of strings, repeats a value, or does not contain `verify`;
- has the `use` value `sig` together with an encryption or key agreement operation in `key_ops`, such as `encrypt` or `deriveKey`;
- has a `kid` that is not a string;
- declares an `alg` that is unsupported or does not fit the key type and curve;
- is an ML-DSA key without an `alg`, with a private key (`priv`), or with a length that does not fit its `alg`;
- is an ML-DSA key whose algorithm the policy does not list;
- is an RSA key that is not bound to one algorithm, when the policy allows [both `RS256` and `PS256`](#change-a-provider-from-rs256-to-ps256).

The provider's other keys stay available. When a token names a key that the provider publishes but Camavel cannot use, and no usable key has the same `kid`, sign-in fails with `Token_exchange_failed` and the reason, for example `RSA key shorter than 2048 bits`. When none of the keys can be used, the error says so and lists the reasons. Camavel caches keys for 5 minutes, so a key that the provider corrects under the same `kid` is used after that time at the latest.

### Keys with the same key ID

[RFC 7517](https://www.rfc-editor.org/rfc/rfc7517.html#section-4.5) recommends a different `kid` for each key, but does not require it. When several keys have the `kid` of a token, Camavel tries each usable one that fits the algorithm, in the order of the key set, and accepts the token if one of them verifies it. It does not try keys with another `kid`.

- It tries at most four keys for one `kid`. Only keys that can verify the token count, also in a list that you pass to `Jwk_verify.verify_id_token` yourself. Keys that do not fit the algorithm or the policy, and keys with a wrong size, do not count. If a provider publishes more usable keys than that with one `kid`, tokens signed by the later ones are refused with `Invalid JWT signature`.
- For a token without a `kid`, it tries all keys that fit. Their number is limited only by the size of the key set: a response from `jwks_uri` above 128 KiB (131,072 bytes) is refused.
- An invalid signature does not cause a new request for the keys. If a provider replaces a key but keeps its `kid`, sign-in can fail until the cached keys are 5 minutes old.

### Providers with short RSA keys

Check the keys in your provider's `jwks_uri` before you upgrade to 0.4.0. RFC 7518 requires at least 2048 bits for `RS256` and `PS256`, and a token signed with a shorter key is now refused.

Yahoo is one example. On 2027-01-01 (UTC), some of the RS256 keys in [its key set](https://api.login.yahoo.com/openid/v1/certs) had 1024 bits. The set changes over time. Tokens signed with a 1024-bit key are refused. A token signed with another published key can be accepted when the key meets the requirements above, your policy allows the algorithm, and the token's claims are valid. We do not know which key Yahoo uses for a given application.

If your provider signs with a short key, ask it to use a longer RSA key or another accepted algorithm for your client. A change to `id_token_policy` does not change what the provider sends.

### Update a configuration record for 0.4.0

`Provider.config` has two new fields, `id_token_policy` and `trusted_audiences`. You only need this step when your code builds the record itself instead of calling `Provider.google`, `Provider.github`, or `Provider.oidc_discover`:

```ocaml
open Camavel_driver_oauth

let config ~client_secret ~redirect_uri ~endpoints : Provider.config =
  {
    kind = Oidc { name = "idp"; issuer = "https://idp.example.com" };
    provider_id = "idp";
    client_id = "client-id";
    client_secret;
    redirect_uri;
    scopes = [ "openid"; "email"; "profile" ];
    endpoints;
    require_oidc_id_token = true;
    id_token_policy = Jwk_verify.Policy.default; (* new in 0.4.0 *)
    trusted_audiences = []; (* new in 0.4.0 *)
    allow_insecure_http_for_tests = false;
  }
```

`Oauth_client.create` raises `Invalid_argument` when a `Google` or `Oidc` record sets `require_oidc_id_token = false` and also limits `id_token_policy`, because that policy would have no effect. It does the same when `trusted_audiences` is not empty.

::: warning
A record with `require_oidc_id_token = false` and the default policy is accepted, also for the kinds `Google` and `Oidc`. Camavel then does not verify an ID token. It reads the profile from `userinfo_endpoint` and expects the format of GitHub's `/user` response. Use this only for an OAuth provider that does not issue ID tokens.
:::

### Update stored OAuth functions for 0.4.0

`Oauth_client.create` and `Jwk_verify.verify_id_token` have a new optional argument, `?external_verifiers`, and `verify_id_token` also has `?policy` and `?trusted_audiences`. `Provider.google` and `Provider.oidc_discover` have two: `?id_token_policy` and `?trusted_audiences`. Ordinary calls compile as before. You only need this step when your code does one of the following:

- It stores one of these functions, or a partial application of it, where the old type is written out, such as in a record field.
- It checks `Oauth_client`, `Jwk_verify`, or `Provider` against a module type with the old signature.

Wrap the function to get its old type back:

```ocaml
open Camavel_driver_oauth

let create ~net ~clock ?https ?state_ttl_s config =
  Oauth_client.create ~net ~clock ?https ?state_ttl_s config

let verify_id_token ~jwks ~expected_issuer ~expected_audience ~expected_nonce
    ~now_s ?clock_skew_s token =
  Jwk_verify.verify_id_token ~jwks ~expected_issuer ~expected_audience
    ~expected_nonce ~now_s ?clock_skew_s token

let google ~client_id ~client_secret ~redirect_uri ?scopes ?endpoints
    ?allow_insecure_http_for_tests () =
  Provider.google ~client_id ~client_secret ~redirect_uri ?scopes ?endpoints
    ?allow_insecure_http_for_tests ()

let oidc_discover ~net ~clock ?https ~name ~issuer ~client_id ~client_secret
    ~redirect_uri ?scopes ?allow_insecure_http_for_tests () =
  Provider.oidc_discover ~net ~clock ?https ~name ~issuer ~client_id
    ~client_secret ~redirect_uri ?scopes ?allow_insecure_http_for_tests ()
```

For a module type, put the wrapper after an `include` of the module, for example `struct include Oauth_client let create = ... end`.

Browse the full module signatures in the <a :href="withBase('/api/camavel_driver_oauth/index.html')" target="_self"><code>camavel_driver_oauth</code> API reference</a>.
