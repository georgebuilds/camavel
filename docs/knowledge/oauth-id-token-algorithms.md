---
type: "architecture"
title: "OAuth ID token algorithms"
description: "Which ID token algorithms the OAuth driver verifies, how a provider is limited to some of them, and which keys and headers are refused."
tags: ["camavel", "oauth", "oidc", "jwks", "security"]
---

# OAuth ID token algorithms

`Camavel_driver_oauth.Jwk_verify` verifies `RS256`, `ES256`, `ES384`, and `EdDSA` (Ed25519). The identity provider chooses the algorithm. `none` and the `HS*` family are not in the `alg` type, so a token that names one is refused before a key is selected.

A key and a token match only when the token `alg`, the key type, the curve, and the `alg` of the JWK (when it is present) agree. ECDSA signatures must be the fixed-length `r || s` form of RFC 7518 section 3.4. DER signatures are refused.

## Policy

`Provider.config.id_token_policy` lists the algorithms accepted from one provider. It is checked before a key is selected.

- `Policy.default` contains all four algorithms and is written out by hand. Adding an algorithm to the `alg` type does not add it to the default, so each addition is a separate decision with a changelog entry.
- Discovery metadata (`id_token_signing_alg_values_supported`) is not read. It must not widen a policy. Narrowing by it was left out because a provider that advertises incorrectly would stop working without a configuration change.
- A policy refusal reuses `Forbidden_algorithm`, and the header refusals below reuse `Malformed_jwt`, so `verify_error` did not change.

## Refused headers and skipped keys

A token with any `crit` member, or with a `kid` that is not a string, is refused.

`parse_jwks_json` skips each key that cannot be used, as RFC 7517 section 5 recommends, so one bad key does not stop sign-in with the others. It covers malformed keys, RSA keys under 2048 bits (RFC 7518 section 3.3), `key_ops` without `verify`, and a `kid` that is not a string. The signature check tests the RSA size again, because `jwk` is a public type and a caller can build one without the parser.

Skipping is silent. A token from a skipped key normally fails with `Unknown_kid`, which also causes one more JWKS request for that callback.

## Lifetime and tests

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.

`drivers/oauth/test/es384_wycheproof.json` holds the published Wycheproof vectors. `scripts/oauth-browser-smoke.mjs` signs in through Chromium against a provider on another site, and checks that a forged token and an algorithm outside the policy are refused. It uses a browser because tests that only inspect headers do not show how a browser treats the session cookie.
