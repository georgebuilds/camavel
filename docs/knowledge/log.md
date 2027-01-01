# Activity Log

## 2027-01-01

- Prepared v0.4.0 with the social sign-in and TOTP changes of #84 to #90. Applications change their dependency range to `>= 0.4.0` and `< 0.5.0`.
- Updated [OAuth accounts](oauth-accounts.md) with the page that has the correction scripts.
- Updated [Production image and starter toolchain](release-toolchain.md) with the places that contain the release version.
- Updated [TOTP enrolments](totp-enrolments.md) with the update for the used step, raw-byte secrets, and exact limits for replay and accepted codes.
- Updated [OAuth accounts](oauth-accounts.md) with exact subjects, and with the rules for the correction of stored accounts, the source behind a provider name, and the accepted forms of an ID token and a subject.
- Updated [OAuth ID token algorithms](oauth-id-token-algorithms.md) with the limit of four keys that share a key ID, and with the entries that count for the rule of one algorithm for each RSA key.
- Updated [OAuth ID token algorithms](oauth-id-token-algorithms.md) with the trusted audiences of a provider.
- Added [OAuth accounts](oauth-accounts.md) with the rule that each provider name belongs to one provider.

## 2026-12-31

- Updated [Production image and starter toolchain](release-toolchain.md) with the network check before the browser sign-in of the Debian image job.
- Added [TOTP enrolments](totp-enrolments.md) with the recorded algorithm, the permanent legacy configuration, and the SHA-256 confirmation.
- Updated [OAuth ID token algorithms](oauth-id-token-algorithms.md) with the connection point for an external ML-DSA verifier, the state of ML-DSA, and its review date of 2027-03-31.
- Updated [OAuth ID token algorithms](oauth-id-token-algorithms.md) with PS256, which needs a policy, and the `Ed25519` name.
- Updated [OAuth ID token algorithms](oauth-id-token-algorithms.md) with provider policies, refused tokens, skipped provider keys, and the limits on key requests.
- Added [OAuth ID token algorithms](oauth-id-token-algorithms.md) with ES384 verification and its key checks.
- Updated [Production image and starter toolchain](release-toolchain.md) with the lower-bounds build and the sandboxed macOS tests, which cover two causes of opam-repository CI failures for v0.3.2.

## 2026-12-30

- Prepared v0.3.2 with the mail, queue, session, billing, and driver fixes from #80. Applications can retain the 0.3 dependency range.
- Added [Production mail delivery](mail-delivery.md): production processes require a mail transport, and password reset messages are queued.
- Updated [Task scheduling](task-scheduling.md) for concurrent ticks and [Camavel Facture billing add-on](camavel-facture.md) for checkout replacement and webhook recovery.

## 2026-12-27

- Recorded the [production image and starter toolchain](release-toolchain.md), including the Debian 13 and PostgreSQL upgrade rehearsals.
- Prepared v0.3.1 with the Debian 13 image, PostgreSQL 19 CI, and Vite 8 starters. Applications can retain the 0.3 dependency range.

## 2026-12-17

- The Camavel 0.3 release line adds `camavel_facture`, uses application dependency bounds `>= 0.3.0` and `< 0.4.0`, and publishes all eighteen MIT packages with `available: os != "win32"`.

## 2026-12-14

- Updated [Camavel Facture billing add-on](camavel-facture.md) with Phase 4 `Camavel_facture.Config_check` production preflight, `Stripe.Adopt` and incremental webhook adoption hooks, and the compiled-snippet VitePress billing guide (`docs/guide/facture.md`).
- Updated [Camavel Facture billing add-on](camavel-facture.md) with Phase 3 invoice sync and fresh hosted redirects, Stripe Tax and Tax IDs, Billing Meters event reporting, transition-guarded dunning hooks and `Mailables`, GDPR `Privacy.unlink_billable`, retention `Prune`, and the standalone `camavel-facture` operator CLI.
- Updated [Camavel Facture billing add-on](camavel-facture.md) with Phase 2 multi-item subscription lifecycle mutations, zero-N+1 batched item queries, terminal-state monotonic SQL guards, hosted Stripe Billing Portal redirects, and the 6-state `/settings/billing` starter surface.
- Added [Camavel Facture billing add-on](camavel-facture.md) Phase 1 architecture notes for `packages/camavel_facture/`, dual-owner storage, PCI-DSS SAQ A hosted Checkout reservations, PII-minimized webhook ledger, and compile-time `Middleware.billing_scope`.

## 2026-12-11

- Recorded [cron step semantics](task-scheduling.md) and [SSR recovery after cancellation](inertia-ssr-recovery.md).
- The Camavel 0.2 release line includes both fixes and uses application dependency bounds `>= 0.2.0` and `< 0.3.0`.
