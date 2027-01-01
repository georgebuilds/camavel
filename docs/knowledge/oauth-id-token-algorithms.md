---
type: "architecture"
title: "OAuth ID token algorithms"
description: "Which ID token algorithms the OAuth driver verifies, how a provider is limited to some of them, and which keys and headers are refused."
tags: ["camavel", "oauth", "oidc", "jwks", "security"]
---

# OAuth ID token algorithms

`Camavel_driver_oauth.Jwk_verify` verifies `RS256`, `PS256`, `ES256`, `ES384`, and `EdDSA` (Ed25519). The identity provider chooses the algorithm. ML-DSA needs a [verifier from the application](#ml-dsa-connection-point). `none` and the `HS*` family are not in the `alg` type, so a token that names one is refused before a key is selected.

A key and a token match only when the token `alg`, the key type, the curve, and the `alg` of the JWK (when it is present) agree. ECDSA signatures must be the fixed-length `r || s` form of RFC 7518 section 3.4. DER signatures are refused.

`PS256` uses SHA-256 for the message and for MGF1, and a salt of exactly 32 bytes (RFC 7518 section 3.5). Each signature format is refused under the other name. mirage-crypto does not check the width of the RSA result for a modulus of 8k + 1 bits, such as 2049, so `Jwk_verify` checks it first (RFC 8017 section 8.1.2).

`RS256` and `PS256` share the RSA key type, and RFC 8725 section 3.1 requires one algorithm for each key. When a policy allows both, each RSA key that can verify is used for exactly one of them: `Key_set.for_policy` skips an RSA key without an `alg`, and a key whose modulus the key set contains for both algorithms under any `kid`. `Key_set.of_json` skips an entry that cannot verify first, for example for `"use": "enc"` or a `key_ops` without `verify`, so such an entry does not count. Every record in a list that a caller builds itself counts. `verify_id_token` applies the same rule, because a caller can pass records that did not come from the parser. A policy with one of the two algorithms, including the default, binds every RSA key by itself and does not skip any. A provider that changes the algorithm needs a separate key with its own `kid`.

`mirage-crypto-pk` before 2.3.0 raises `Invalid_argument` for the signature values 0 and 1. The driver treats that as an invalid signature, so its lower bound can stay at 2.0.0.

`Ed25519` is the RFC 9864 name for `EdDSA` with an Ed25519 key. Both names read as the `EdDSA` constructor, so a token and its JWK can each use either name, and the one `Jwk_verify.EdDSA` entry in a policy covers both. A second constructor would let a provider's change of name stop sign-in without a security benefit, because Ed448 keys are not supported and the old name is therefore not ambiguous here.

## Policy

`Provider.config.id_token_policy` lists the algorithms accepted from one provider. It is checked before the provider's keys are requested.

- `Policy.default` contains `RS256`, `ES256`, `ES384`, and `EdDSA`, and is written out by hand. `PS256` is left out, so a provider has to opt in. Adding an algorithm to the `alg` type does not add it to the default, so each addition is a separate decision with a changelog entry.
- Discovery metadata (`id_token_signing_alg_values_supported`) is not read. It must not widen a policy. Narrowing by it was left out because a provider that advertises incorrectly would stop working without a configuration change.
- A policy refusal reuses `Forbidden_algorithm`, and the header refusals below reuse `Malformed_jwt`, so they did not need a new case in `verify_error`.
- `Oauth_client.create` refuses a `Google` or `Oidc` record that turns off ID token verification and limits the policy. A record with the default policy is still accepted, because the field is mandatory and the default does not show that a limit was expected. Applications can use such a record for an OAuth provider without ID tokens. The callback then reads UserInfo in GitHub's format and does not verify an ID token.

## Audiences

`aud` must contain the client ID, and every other value must be in `Provider.config.trusted_audiences`, which is empty by default (OpenID Connect Core section 3.1.3.7, step 3). An `azp` of the client ID alone is not sufficient, because it shows who asked for the token and not who else receives it.

- The `azp` checks did not change and come first. A token that was refused before therefore keeps its error, and only a newly refused token gives `Untrusted_audience`.
- `Untrusted_audience` does not carry the audience, so token content does not reach a log through it. This does not apply to every error: `Audience_mismatch`, `Azp_mismatch`, and `Issuer_mismatch` still contain claims, as before. It is a new constructor, because `Audience_mismatch` means that the client ID is missing, and `Malformed_jwt` would be wrong for a well-formed token.
- An empty or repeated entry is refused in code and in a variable, and a blank variable is refused as well. A list that would be ignored is also refused: with `require_oidc_id_token = false`, or as `OAUTH_GITHUB_TRUSTED_AUDIENCES`.
- Camavel does not decode a generic OIDC provider from variables, so `Provider.decode_trusted_audiences` is public for applications that do.

## ML-DSA connection point

Camavel does not contain an ML-DSA implementation. `Jwk_verify.External_verifier` lets an application supply one for `ML-DSA-44`, `ML-DSA-65`, or `ML-DSA-87` (RFC 9964), through `Oauth_client.create ?external_verifiers` or `verify_id_token ?external_verifiers`. Camavel has not verified any implementation.

- The policy must also list the algorithm. A verifier alone does not have an effect, and `Policy.default` does not contain ML-DSA. When the configuration requires an ID token, `Oauth_client.create` refuses a policy that lists ML-DSA without exactly one verifier, because every sign-in with it would fail.
- `verify_id_token` returns `Forbidden_algorithm` for an ML-DSA token before key selection when the policy does not list its algorithm, or when it does not have exactly one verifier. Errors that depend on the keys come only after these checks. Two verifiers could disagree, so neither is used.
- `External_verifier.make` refuses `none`, `HS*`, and the built-in algorithms, so a verifier cannot replace a built-in check.
- `Jwk_verify` reads the `AKP` key, requires its `alg`, refuses `priv`, and checks the FIPS 204 lengths of the key and the signature. It checks the key length again at verification, because `jwk` is a public type.
- The application's function does the complete FIPS 204 verification, including decoding and refusing keys and signatures. Camavel checks the JOSE structure, the algorithm, the lengths, and the claims.
- An exception counts as an invalid signature. `Eio.Cancel.Cancelled`, `Out_of_memory`, `Stack_overflow`, and `Sys.Break` are raised again with their backtrace. As a failed signature, they would look like a sign-in error, and the next key would be tried.
- `parse_jwks_json` and `Key_set.of_json` return valid ML-DSA keys for every caller. `Key_set.for_policy` skips those whose algorithm the policy does not allow, and `Oauth_client` applies it. Sign-in works as before for clients without ML-DSA, but the reason for such a key changed: when an error names it, it says that the policy does not allow the algorithm. Before, it said that the algorithm is unsupported.
- `?external_verifiers` is an optional argument of the existing functions. This changes their types, so code that stores them under the old type or checks the old module signature needs a wrapper. Separate functions would have avoided that, but would have left two entry points for the same check.

The state on 2026-12-31:

- The standards are final: FIPS 204 and RFC 9964.
- Okta [plans](https://www.okta.com/blog/identity-security/post-quantum-cryptography-readiness/) ML-DSA token signing for Auth0 in the second quarter of 2027 and for Okta in the second half of 2027, as an option next to `RS256`.
- mirage-crypto 2.4.1 does not contain ML-DSA. The opam package `mldsa` 0.2.1 implements it, but its own policy says that it did not have an independent cryptographic audit.

A built-in version needs a mirage-crypto release with ML-DSA or an independent audit of a released package, and then the NIST ACVP and Wycheproof vectors. **Review this by 2027-03-31**, before the Auth0 date.

## Refused tokens and skipped keys

A token is refused when its header has any `crit` member or a `kid` that is not a string, or when its header or payload repeats a member. JSON readers disagree about which of two equal names counts, so a repeated member could mean something else to another reader. Only the top level is checked, not nested objects.

`Key_set.of_json` skips each key that cannot be used, as RFC 7517 section 5 recommends, so one bad key does not stop sign-in with the others. It keeps the `kid` and a fixed reason for each skipped key. The reasons never contain key content, because they reach error messages. The signature check tests the RSA size and the declared `alg` again, because `jwk` is a public type and a caller can build one without the parser.

`parse_jwks_json` still returns `Ok []` when no key is usable. `Oauth_client` turns that into an error with the reasons.

## Keys with the same key ID

RFC 7517 section 4.5 recommends distinct key IDs and does not require them. `verify_id_token` tries the keys with the `kid` of the token in the order of the set, and at most four (`max_keys_for_kid`). Only keys that can verify count: they fit the algorithm, have a valid size, and are not excluded by the policy. The size is checked before the limit, because a caller can build a list that did not pass the parser. The limit bounds the work for one token, and Haskavel has the same one. Earlier releases did not have a limit. An invalid signature does not cause a key request, because a token could then cause requests.

A token without a `kid` is tried with every key that fits. The limit does not apply, because such a token does not select a key, and a provider with five keys of one type would stop working. The 128 KiB limit for a key set is then the only one. We estimate that such a set holds more than 700 P-384 keys, and that they take about 2 seconds for one token on an Intel N150. This is an estimate from the size of one key and the time of one verification, not an upper limit. Only the provider can cause this, because both the keys and the token come from its endpoints, and it can already sign in as any of its users.

## Key requests

`Oauth_client` caches the keys for 5 minutes. These rules limit the requests:

- A token that fails `Jwk_verify.precheck_token` does not cause a request.
- A new `kid` causes a forced request when the keys came from the cache, at most once in 30 seconds for each client. The first rotation after a normal request is therefore found at once.
- A `kid` that the provider publishes but that cannot be used does not cause a forced request.
- Concurrent callbacks share one request and its result, including a failure.
- A request counts when it starts. It is protected from the cancellation of the callback that started it, so its result is always kept.
- Each HTTP request has a 10-second timer. It is not a hard limit, because it works through cooperative cancellation. The DNS lookup runs `getaddrinfo` in a system thread that cannot be interrupted, so a slow lookup can hold a callback, or the shutdown of the server, for longer.

The cache age and the 30-second interval use both clocks, and the one that shows more elapsed time decides:

- `Mtime_clock.now` covers a wall clock that is set back, which must not extend the use of a removed key.
- The wall clock covers suspend. On Linux, `Mtime_clock.now` in `mtime` 2.0.0 to 2.2.0 uses `CLOCK_MONOTONIC`, which stops while the host is suspended.

A wall clock that is set forward can cause an earlier request, which is harmless. One case remains: when the host is suspended and the wall clock is also set back by a similar or larger amount, neither clock shows the time in suspend. A removed key can then stay trusted until the host has run for 5 minutes since the keys were requested.

Token times use only the wall clock. `mtime` is a direct dependency because of these rules. Eio has a monotonic clock, but only the application can pass it in.

The limit is shared by all callbacks of a client. If another unknown key ID used it just before a real rotation, sign-in with the new key fails until the interval ends.

The client holds this state, so an application must keep one client for each provider.

## Lifetime and tests

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.

`PS256` does not last longer than `RS256` in those timelines. It is for providers that offer or require it.

`drivers/oauth/test/es384_wycheproof.json` and `rsa_wycheproof.json` hold published Wycheproof vectors. `ml_dsa_rfc9964.json` holds the three JOSE examples of RFC 9964. The tests compare the bytes that a verifier receives with the values in the RFC, and use a fake signature for the other cases, so they do not test an ML-DSA implementation. The RSA file covers PS256 with 2048, 3072, and 4096-bit keys, other salt lengths and hashes, and valid RS256 signatures with 3072 and 4096-bit keys. `scripts/oauth-browser-smoke.mjs` signs in through Chromium with ES384 and PS256 against a provider on another site, and checks that a forged token, an algorithm outside the policy, and an untrusted audience are refused. It also signs in with a token for a trusted second audience. It uses a browser because tests that only inspect headers do not show how a browser treats the session cookie.
