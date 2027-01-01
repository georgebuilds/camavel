---
type: "architecture"
title: "OAuth ID token algorithms"
description: "Which ID token algorithms the OAuth driver verifies and how keys are matched to them."
tags: ["camavel", "oauth", "oidc", "jwks", "security"]
---

# OAuth ID token algorithms

`Camavel_driver_oauth.Jwk_verify` verifies `RS256`, `ES256`, `ES384`, and `EdDSA` (Ed25519). The identity provider chooses the algorithm. `none` and the `HS*` family are not in the `alg` type, so a token that names one is refused before a key is selected.

A key and a token match only when the token `alg`, the key type, the curve, and the `alg` of the JWK (when it is present) agree. ECDSA signatures must be the fixed-length `r || s` form of RFC 7518 section 3.4. DER signatures are refused.

An unusable P-384 key is skipped, as RFC 7517 section 5 recommends. A malformed RSA, P-256, or Ed25519 key still makes the whole JWKS invalid.

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.

`drivers/oauth/test/es384_wycheproof.json` holds the published Wycheproof vectors. `scripts/oauth-browser-smoke.mjs` signs in through Chromium against a provider on another site, because tests that only inspect headers do not show how a browser treats the session cookie.
