# Changelog

All notable changes to Camavel are documented in this file.

Camavel follows pre-1.0 Semantic Versioning across all eighteen opam packages, with public `.mli` interfaces tracked in `docs/reference/opam-manifest.json`.

## [0.4.0] - YYYY-MM-DD

### Upgrade

Change the application dependency range to `>= 0.4.0` and `< 0.5.0`. Most applications do not need anything else: this release does not have a new migration or a new required setting, only the version ranges in `dune-project` and `<app>.opam` and the Caddy image in `compose.prod.yaml` changed in the generated files, and existing sessions and two-factor authentication secrets stay valid. Applications that use or used `camavel_driver_oauth` or `camavel_socialite` must also check these points before they deploy. Start with the [short check](https://georgebuilds.github.io/camavel/guide/upgrading.html#short-check) of the upgrade page.

- **Provider names (both packages):** give each provider its own name, and use `google` and `github` only for the built-in providers. If a name was ever used by another provider or issuer, also one that you removed, [correct the stored accounts](https://georgebuilds.github.io/camavel/guide/correct-social-accounts.html#provider-names) before you start `0.4.0`, because a user of one provider could reach the account of a user of the other one.
- **User IDs from a `userinfo_endpoint` (both packages):** if IDs at your provider can start or end with whitespace, [correct the stored accounts](https://georgebuilds.github.io/camavel/guide/correct-social-accounts.html#subject-identifiers) first. Earlier releases removed the whitespace, so two users could reach one account. Both corrections end the sessions of the affected accounts. If two people could have opened an account, also [hold all access to it](https://georgebuilds.github.io/camavel/guide/correct-social-accounts.html#hold-the-affected-accounts) until its owner is proven.
- **ID tokens with several audiences (`camavel_driver_oauth`):** list each audience that you trust next to your client ID in `trusted_audiences`. See [ID tokens with several audiences](https://georgebuilds.github.io/camavel/guide/upgrading.html#id-tokens-with-several-audiences).
- **Short RSA keys (`camavel_driver_oauth`):** check that your provider signs with at least 2048 bits. Some providers still publish shorter keys, for example [Yahoo](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#providers-with-short-rsa-keys).
- **Code that uses the types of `camavel_driver_oauth`:** add the new cases and record fields under **Breaking changes**.

Applications that use the generated `compose.prod.yaml` keep Caddy 2.9 until you change the image to `caddy:2.11-alpine` yourself. This is recommended, but `0.4.0` does not require it. Caddy 2.11 has a default limit of 16 KiB for the headers of a request, so larger requests can fail, and it removes request headers with `_` or `.` in the name, so check these first. See [Update Caddy in an existing application](https://georgebuilds.github.io/camavel/cookbook/production-caddy-docker.html#_6-update-caddy-in-an-existing-application).

### Breaking changes

Types and functions of `camavel_driver_oauth`:

- `Jwk_verify.verify_error` has the new constructor `Untrusted_audience`, without data. `Jwk_verify.alg` has `ES384`, `PS256`, `ML_DSA_44`, `ML_DSA_65`, and `ML_DSA_87`, and `Jwk_verify.jwk` keys can be `` `P384 `` or `` `Akp ``. Code that matches one of these types exhaustively needs the new cases.
- `Provider.config` has the new fields `id_token_policy` and `trusted_audiences`. Code that builds the record must set them, for example to `Jwk_verify.Policy.default` and `[]`. See [Update a configuration record](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#update-a-configuration-record-for-0-4-0).
- `Oauth_client.create`, `Jwk_verify.verify_id_token`, `Provider.google`, and `Provider.oidc_discover` have new optional arguments. Ordinary calls do not change. Code that stores one of them, or a partial application of it, under its old type does not compile, and neither does code that checks the module against its old signature. They need a small wrapper. See [Update stored OAuth functions](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#update-stored-oauth-functions-for-0-4-0).
- `Oauth_client.create` refuses a Google or OIDC record that turns off `require_oidc_id_token` and also limits `id_token_policy` or sets `trusted_audiences`.
- `Jwk_verify.parse_jwks_json` also returns a provider's valid ML-DSA keys. `Jwk_verify.Key_set.for_policy` removes the keys that a policy does not allow, and `Oauth_client` applies it.

Sign-in with `camavel_driver_oauth` and `camavel_socialite`:

- One name for two providers, and the names `google` and `github` for any other provider, are refused. The provider constructor returns an error, or `create` raises `Invalid_argument`. Where Camavel does not verify an ID token, which includes all of `camavel_socialite`, two token endpoint URLs count as two providers. See [Provider names](https://georgebuilds.github.io/camavel/guide/upgrading.html#provider-names).
- The user ID from a `userinfo_endpoint` is used exactly as the provider sends it. An ID that is only whitespace stays refused, and one with outer whitespace is logged as a warning without the value. See [Subject identifiers](https://georgebuilds.github.io/camavel/guide/upgrading.html#subject-identifiers).

Sign-in with `camavel_socialite` and a `Standard_oidc` provider:

- When the provider also sends an ID token, Camavel must be able to read a single string `sub` from it, and the UserInfo response must have exactly the same one. Otherwise sign-in fails with `Userinfo_failed`. A UserInfo response that repeats `sub` is always refused. Without an ID token, `sub` can still be a whole number. See [Subjects are compared exactly](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#subjects-are-compared-exactly).
- An `id_token` that is empty, `null`, or not a string is refused with `Token_exchange_failed`.

Sign-in with `camavel_driver_oauth` refuses these ID tokens, which earlier releases accepted:

- Tokens that name an audience other than your client ID, unless it is in `trusted_audiences`. Before, an `azp` claim with your client ID was sufficient.
- Tokens signed with an RSA key shorter than 2048 bits.
- Tokens with a `crit` header, including an empty or malformed one. Camavel does not implement any critical extension.
- Tokens whose `kid` header is not a string, including `null`.
- Tokens whose header or payload repeats a JSON member.
- Tokens signed with a provider key that repeats a JSON member, whose own `kid` is not a string, or whose `key_ops` is malformed, repeats a value, does not contain `verify`, or contradicts `"use": "sig"`. A JWKS document that repeats a member is refused completely.
- Tokens that only the fifth or a later usable key with the same `kid` can verify. Camavel tries at most four. Tokens without a `kid` are not affected. See [Keys with the same key ID](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#keys-with-the-same-key-id).

### Added

ID token algorithms in `camavel_driver_oauth`:

- `ES384` with P-384 keys is accepted by default, next to `RS256`, `ES256`, and `EdDSA`, so sign-in keeps working when a provider moves away from P-256.
- `PS256` is accepted when the provider's `id_token_policy` lists it. When a policy lists both `RS256` and `PS256`, each RSA key must declare its `alg`, and one key cannot be published for both. `Key_set.for_policy` reports the keys that this excludes. See [Accept PS256](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#accept-ps256).
- `Ed25519`, the RFC 9864 name for `EdDSA` with an Ed25519 key, is accepted in tokens and provider keys. Both names mean the same algorithm, also in a policy.
- `Provider.google` and `Provider.oidc_discover` accept `?id_token_policy`, which limits the algorithms of one provider. Without it, all four default algorithms are accepted. See [Limit the algorithms of a provider](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#limit-the-algorithms-of-a-provider).
- An application can connect its own ML-DSA verifier (`Jwk_verify.External_verifier`, `Oauth_client.create ?external_verifiers`) for providers that sign ID tokens with `ML-DSA-44`, `ML-DSA-65`, or `ML-DSA-87`. This is a connection point only: Camavel does not contain an ML-DSA implementation and has not verified any. The provider's `id_token_policy` must also list the algorithm, and the default policy does not. See [Connect an ML-DSA verifier](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#connect-an-ml-dsa-verifier).

Other additions:

- `Provider.google` and `Provider.oidc_discover` accept `?trusted_audiences`, and `Provider.decode_google` reads `OAUTH_GOOGLE_TRUSTED_AUDIENCES`. `Provider.decode_trusted_audiences` reads the variable of another provider. See [Trust another audience](https://georgebuilds.github.io/camavel/guide/oauth-social-login.html#trust-another-audience).
- `Jwk_verify.Key_set.of_json` reports why each provider key was skipped, and `Jwk_verify.precheck_token` makes the token checks that do not need a key.
- `Camavel.Auth.Totp.Enrolment` stores the algorithm, digits, and period of an authenticator app together with its secret, in the same text column. It also reads a secret that is stored alone as Base32 text, as SHA-1 with 6 digits and 30 seconds (`Totp.legacy_config`), so applications with these defaults do not need a migration. For other rows, see [Secrets with other settings](https://georgebuilds.github.io/camavel/guide/authentication-and-sessions.html#secrets-with-other-settings) and [Secrets stored as raw bytes](https://georgebuilds.github.io/camavel/guide/authentication-and-sessions.html#secrets-stored-as-raw-bytes).
- `Totp.Enrolment.confirm` lets an application offer SHA-256, and records SHA-1 when the user's app ignores it. SHA-1 stays the default. See [Record the algorithm of each enrolment](https://georgebuilds.github.io/camavel/guide/authentication-and-sessions.html#record-the-algorithm-of-each-enrolment).

### Changed

- The bundled `compose.prod.yaml` uses `caddy:2.11-alpine` instead of `caddy:2.9-alpine`, so applications that `camavel new` generates support X25519MLKEM768 key exchange between the browser and Caddy. Clients without it still connect. This does not change certificates, sign-in, or signed data. Existing applications keep their image, see **Upgrade**.
- `camavel_driver_oauth` skips a provider key that it cannot use and keeps the provider's other keys available. Before, one malformed RSA, P-256, or Ed25519 key stopped sign-in for the whole provider. The sign-in error names the reason when a token needs a skipped key, or when the provider does not publish any usable key.
- `camavel_driver_oauth` checks the algorithm of an ID token before it requests the provider's keys, shares one request between concurrent callbacks, and requests the keys again for a new key ID at most once in 30 seconds for each client. Create one `Oauth_client` for each provider and keep it, because the client holds the key cache. The age of the keys is measured with `mtime` together with the system clock, so time in suspend counts, and setting the system clock back does not extend it.
- `Camavel.Auth.Totp.verify_at_step` returns the latest matching time step when a code is the same in several steps of the window. Before, it returned the earliest, so a stored step could leave the code valid once more. For the same arguments, it accepts the same codes as before. After you store the later step, the codes of all earlier steps are refused.
- `camavel_driver_oauth` depends directly on `mtime` (2.0.0 or later), and `camavel_socialite` on `logs` (0.7.0 or later). Other dependencies of Camavel already install both.
- Requests to sign-in providers name the release in `User-Agent`, as `Camavel-OAuth/0.4.0` and `Camavel-Socialite/0.4.0`. Before, both said `0.1`.

### Fixed

- `camavel_driver_tls` requires `tls` and `tls-eio` 2.1.1 or later. It does not build with the older versions that its package file allowed.
- Package tests that need IP sockets are skipped where the build sandbox denies them, such as opam's on macOS, and the SMTP and TLS driver tests do not depend on how the machine resolves `localhost`.

### Packages

This release provides the eighteen MIT-licensed opam packages in six GitHub release archives. The five production drivers have independent archives.

## [0.3.2] - 2026-12-30

### Upgrade

The application dependency range `>= 0.3.0` and `< 0.4.0` covers this release. Follow the [0.3.2 upgrade steps](docs/guide/upgrading.md#upgrading-a-0-3-0-or-0-3-1-application-to-0-3-2). In particular:

- **Production mail:** the web server, queue worker, and scheduler refuse to start in production without a mail transport. Install a driver, or set `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true` in staging. Previously mail was written to disk and recorded as sent.
- **Password reset mail:** newly generated applications queue reset messages, so production needs a worker on the `mail` queue. The generated Compose file runs one. Existing applications can make the same change.
- **HTTP client credentials:** a client with a `base_url` sends its default credentials only to that origin. Pass credentials explicitly when you call another host.
- **Password-hash upgrades:** applications with their own user repository, including generated ones, should add `Camavel.Auth.with_password_rehash` with an update that applies only while the stored hash equals the verified one.
- **Stripe meters:** a restricted Stripe key needs read access to billing meters for metered subscriptions.
- **Existing Compose files** need the mail settings in their `environment` block.
- **Full applications** must declare `camavel_sanctum` and `camavel_facture` in `dune-project`.

### Added

- `Camavel_driver_tls.tls_upgrader` and `Client_tls.upgrader` provide verified TLS for the SMTP and Redis drivers.
- `app/mail/mail_transport.ml` in generated applications supplies one mail transport to the web server, the worker, and the scheduler. `Worker_cli` and `Schedule_cli` accept `?make_mail`.
- `-- camavel: sqlite-rebuild=true` rebuilds a referenced SQLite table without changing the rows that reference it, and checks all foreign keys before it commits.
- `Auth.request_password_reset ?on_issued`, `Auth.with_password_rehash`, `Auth.Throttle.reserve_login`, `Trusted_proxy.throttle_key`, `Session_store.Unavailable`, `Jobs.defer_current`, `Redis_session_store.on_password_reset`, and `Http_redirect.for_server`.

### Changed

- `HEAD` requests use the `GET` route when a path does not have a `HEAD` route, and `Allow` lists `HEAD`.
- Rate limits count IPv6 clients by `/64` network.
- The scheduler starts each minute's tasks on time while earlier tasks still run, within one shared concurrency limit.
- The server closes connections whose client accepts no data for the idle keep-alive timeout, and streamed bodies wait for the client instead of collecting in memory.
- The in-memory realtime broker keeps replay history for at most 1,024 channels without subscribers.
- An exception in a workflow body fails and compensates the run immediately. Workers without the run's version postpone it. `workflow:retry` finishes an unfinished rollback.
- Facture expires a lapsed checkout session at Stripe before it creates a replacement, retries webhook synchronization for about 26 hours, and recovers unsettled events when Stripe delivers them again. The starter sends existing subscribers to plan management.
- `/_dev/mail` refuses forwarded requests unless remote development access is enabled.
- Generated Vue applications build without Melange. Their manifest declares it for the tests, which still need it.
- `camavel skills:check` compiles Melange examples only in Melange applications.
- The compile-fail tests in generated React applications accept both names of the secret type, so they pass against installed packages.
- `camavel new --force` keeps an existing `.env`, new `.env` files have mode `0600`, and the Vue next steps include `npm install`. `camavel dev` warns when Vite is missing or stops.

### Fixed

- Sessions: a request that is still running no longer restores a session that was revoked or clears the cookie of a newer one. A Redis restart does not sign users out, and an outage returns `503`.
- Authentication: concurrent sign-in attempts count toward the limits before the password check. Verification links apply to the current email address only. Database URLs with unusual passwords are redacted.
- Queue and workflows: claim failures are reported, every claim has its own lease owner, and signals that arrive while a workflow parks are delivered.
- Scheduler: leases are renewed while a task runs, one failed renewal does not stop the task, lease failures count as failures, and IANA daylight-saving rules apply to future dates.
- Mail: an accepted SMTP message is not sent again when the relay closes slowly, a busy delivery does not consume retry attempts, and the SMTP driver tries every address of the relay.
- Cache and storage: flushes affect only their own namespace, counters stay exact, and replaced, copied, or restored files keep matching metadata.
- Database: a PostgreSQL transaction that the server aborted is reported as failed instead of committed. The migration splitter keeps trigger and atomic routine bodies together.
- HTTP: commas in query values are kept, empty optional uploads are skipped, large WebSocket frames are streamed, and page numbers beyond the largest offset return an empty page.
- Drivers: S3 downloads are verified and read with separate deadlines, silent Redis subscriptions reconnect, and TLS redirects accept only names on the loaded certificates.
- Sanctum and Facture: first token use and refused known tokens are recorded, pruning uses constant memory, newer Stripe subscriptions are not overwritten by older data, and billing meters resolve by event name.

### Packages

This release provides the eighteen MIT-licensed opam packages in six GitHub release archives. The five production drivers have independent archives.

## [0.3.1] - 2026-12-27

### Upgrade

- Use Node.js 22.12.0 or later for the Vite 8 starters. The existing Camavel application dependency range `>= 0.3.0` and `< 0.4.0` covers this release.

### Changed

- Build the release image and standalone Dockerfiles on Debian 13 with opam 2.6.1 and verify the stripped native executables in the runtime image.
- Upgrade the Vue, TypeScript React, and Melange starters to Vite 8. Vue uses TypeScript 6 with `vue-tsc`. The React starter loads pages on demand and both React starters load Fast Refresh from their entry modules under the default development Content Security Policy.
- Test PostgreSQL 19 alongside 16 and rehearse a transactional restore and rollback with disposable volumes. The production Compose database uses PostgreSQL 16.

### Fixed

- Wait for PostgreSQL TCP readiness before migrations and check the worker and scheduler process state without an HTTP probe.
- Keep the email address and clear the password after a rejected sign-in in the Melange starter. Chromium exercises authentication, Vite manifests, and live updates on all three generated starters.

### Packages

This release provides the eighteen MIT-licensed opam packages in six GitHub release archives. The five production drivers have independent archives.

## [0.3.0] - 2026-12-17

### Upgrade

- Update application dependency bounds to `>= 0.3.0` and `< 0.4.0`. This minor release adds the `camavel_facture` add-on and new public interfaces across Facture, core packages, and drivers. Recompile code that names `Camavel.Cache.Single_flight.group` for the new parameterized `'a group` type, handle `Oauth_identities.link_error.Session_required` when `Link_existing_account` callbacks run without an authenticated session, and ensure `multipart_form` and `multipart_form-eio` resolve to `>= 0.8.0` and SQLite is `>= 3.35.0`.

### Added

- Optional `camavel_facture` add-on package for Stripe billing: dual-owner (`User` and `Organization`) schema on PostgreSQL 16 and SQLite 3 WAL, hosted Checkout reservations, multi-item subscriptions, hosted Billing Portal sessions, invoices, Stripe Tax and Tax IDs, Billing Meters, PII-minimized signed webhook reconciliation with transactional Jobs queueing, dunning hooks and zero-PPX `Mailables`, GDPR `Privacy.unlink_billable`, retention `Prune`, `Config_check` production preflight, `Stripe.Adopt` incremental adoption hooks, compile-time `Middleware.billing_scope` entitlement gating, offline `camavel_facture.testing` fakes, and the standalone `camavel-facture` operator CLI with optional pure-OCaml TLS transport.
- Optional 6-state `/settings/billing` starter surface (`active`, `trialing`, `confirming`, `past_due`, `grace`, `empty`) and Stripe webhook endpoint across the Vue 3, React 19, Melange, and HTMX starters. `camavel new --minimal` strips the billing surface.
- VitePress billing guide (`docs/guide/facture.md`) with compiler-checked OCaml, TypeScript, and Vue snippets, and refreshed package, roadmap, and knowledge-bundle documentation.
- `Camavel_db.Pool.sqlite_minimum_version`, `Camavel_db.Pool.sqlite_version`, `Camavel_db.Pool.sqlite_version_supported`, `Camavel_db.Error.Sqlite_version_too_old`, and `Camavel_test.Db_harness.{sqlite_version,sqlite_supports_returning,skip_unless_sqlite_returning}` expose and test the SQLite `3.35.0` `RETURNING` floor.
- `Camavel_facture.Stripe.Reconcile.current_event_id ()` exposes the locked webhook event id to transactional hooks.

### Changed

- `camavel_facture` adds a model-based `qcheck-stm` state-machine suite (`with-test` only) covering customers and GDPR unlinking, checkout reservations, subscription monotonic guards, dunning hooks, webhook idempotency, and retention pruning on SQLite and PostgreSQL 16. Set `FACTURE_STM_SEED` and `FACTURE_STM_COUNT` to reproduce or extend a run.
- `Camavel.Cache.Single_flight.group` is parameterized as `type 'a group`, and `Cache.Tiered.make` inherits `l2` locality.
- `Camavel_http.Realtime` buffers and bounds live WebSocket events during subscribe acknowledgement and `replay_since`, adding `Drop_oldest` and `Disconnect_slow_consumer` backpressure.
- All eighteen published opam manifests, including `camavel_inertia_melange.opam`, now declare `available: os != "win32"`.

### Fixed

- Raised the `multipart_form` and `multipart_form-eio` lower bounds in `dune-project` and `camavel_http.opam` from `>= 0.7.0` to `>= 0.8.0` to match the API Camavel compiles against.
- `Camavel_db.Pool.with_pool` now rejects SQLite pools when the linked SQLite library is older than `3.35.0` with `Camavel_db.Error.Sqlite_version_too_old` instead of failing later at runtime with a `RETURNING` syntax error. SQLite integration tests skip cleanly with a clear diagnostic on older libraries while PostgreSQL tests continue to run.
- `Camavel_facture.Stripe.Reconcile` now fires `on_invoice_paid` (and `on_payment_recovered` when applicable) on whichever invoice webhook first observes the transition into `paid`. Previously a delayed `invoice.finalized`, `invoice.payment_failed`, or similar event reconciled after the payment settled stored the authoritative `paid` status silently, so the later `invoice.paid` delivery saw no transition and the receipt hook never fired.
- `Camavel_facture.Stripe.Reconcile` no longer fires `on_checkout_payment_succeeded` or `on_unreserved_checkout_completed` for a Checkout Session whose billing customer was anonymized by `Privacy.unlink_billable`. The paid checkout row is still marked complete so non-PII payment history is preserved for accounting; guest checkouts without a customer are unaffected.
- `Camavel.Mail.Outbox` no longer overwrites a message already marked sent when a failed delivery is recorded.
- `Camavel_facture` persists `Ignored` status for webhooks missing `stripe_object_id` and skips subscription sync and lifecycle hooks for anonymized customers; API base errors redact credentials fail-closed, and payment method upsert and subscription selection are hardened.
- Cancellation propagation and mutex safety fixes preserve `Eio.Cancel.Cancelled` across the pool, worker, realtime, server, dev supervisor, workflows, and Redis, SMTP, and TLS drivers; SQLite dead-letter conflict handling is narrowed.
- OAuth, Redis, S3, and TLS drivers skip unsupported JWK metadata, close sockets under `Eio.Cancel.protect`, harden reconnect and rate-limit nonces, handle empty and final S3 chunks, and validate IPv6 binds and redirects.

### Packages

This release ships eighteen MIT-licensed opam packages in six archives. The core archive includes Camavel, its shared contract, database, migration, HTTP, HTML, Inertia and testing libraries, the CLI, and the optional Socialite, Sanctum, Facture, and Inertia Melange packages. The S3, SMTP, Redis, OAuth, and TLS drivers have independent archives.

## [0.2.0] - 2026-12-11

### Upgrade

- Update application dependency bounds to `>= 0.2.0` and `< 0.3.0`. This minor release adds packages and public interfaces. Recompile code that pattern matches on job retry results to handle the new `Lease_lost` case.

### Changed

- Expanded the zero-Docker, PostgreSQL integration, CLI scaffold, and documentation coverage runs so Codecov measures the database, migration, workflow, HTTP, storage, mail, realtime, and CLI suites together, and added focused tests for previously weak modules.
- `camavel dev` now strips a worker response `Content-Length` header after de-chunking, matching RFC 9112 framing rules instead of forwarding a conflicting length to the browser.
- `Camavel_db.Jobs.fail_or_retry` now fences retries and dead-letters on `leased_by` so a stale worker cannot mutate a job reassigned to another worker, and returns a new `Lease_lost` result when the record is no longer leased by that worker.
- `Camavel.Mail.Outbox` claim markers now carry a timestamp and claims at or past a configurable timeout are reclaimed, with `job_spec` and `register` accepting `?claim_stale_after_s` and a 900 second default. Delivery is at-least-once across the reclaim window, so a crash after the provider accepts a message and before `mark_sent` can deliver it twice; `mark_failed` clears the marker for a controlled retry.

### Fixed

- The scheduler handles cron step values larger than the field range without overflowing. Inertia SSR releases interrupted recovery probes so subsequent requests can recover.

- `Camavel_http.Server` now omits response bodies for `HEAD` requests while preserving the matching `Content-Length` header.
- `camavel schedule:run` and `camavel schedule:work` now return a clean `config_error` for an unsupported `--database-url` scheme instead of raising an uncaught `Invalid_argument`.
- The Redis driver releases connections and pool slots when a command fiber is cancelled, and the starter post indexes apply `Post_policy.view` before listing posts so drafts stay author-only.
- `Camavel.Config` and `Camavel_http.Csrf` preserve brackets for IPv6 origins in `APP_URL`, `ALLOWED_ORIGINS`, and browser `Origin` headers, and `Camavel_http.Realtime.Hub.publish_raw` rejects event names the SSE encoder cannot represent.

### Added

- Inertia v3 deferred, merged, and scroll props, Precognition, history encryption, opt-in Node SSR, per-request head nodes and document attributes, and a TypeScript React starter via `camavel new --react`.
- Durable step workflows, realtime channels, an outbound HTTP/1.1 client, confined static file serving, and optional Redis/Valkey, OAuth/OIDC, and pure-OCaml TLS drivers.
- `camavel_socialite` for OAuth 2.0 with S256 PKCE, `Camavel.Crypto.Field_aead` for encrypted fields, `Camavel.Auth.Totp`, and a legacy password verifier upgrade hook.
- Sanctum operators can list and show tokens, revoke all tokens for a user, and prune retained tokens. Password resets revoke the starter's personal access tokens.

- `Camavel_sanctum.Middleware.authenticate_with_failure_limit` uses `Rate.failure_rule` to check a per-client bearer failure budget before token lookup on the starter's token-enabled routes. The budget allows 20 failures per five minutes and returns `429` with `Retry-After` once exhausted.
- The optional `camavel_sanctum` package installs `camavel-sanctum` with `token:create` and `token:revoke` for personal access token operators.

- `Camavel_sanctum.Credential`, `Middleware.authenticate`, `Middleware.requires`, `Middleware.token_scope`, `Camavel_sanctum.requires`, `Camavel_sanctum.token_scope`, and `Camavel_sanctum.Rate.key_by` authenticate a strict bearer token through the router's `load_principal` seam, attach the owner principal, enforce exact ability requirements, and key `/api` rate limits by public lookup id. `camavel_sanctum.testing` issues real token rows for feature suites.
- `Camavel_http.Session_store.Middleware.wrap` accepts `?skip_persist` so a bearer request can leave a presented session cookie untouched: the session is loaded but no store write or `Set-Cookie` header follows.
- `Camavel.Auth.authenticate` extracts the session-free credential check from `Auth.login`, and `Auth.create` accepts an atomic `on_password_reset` hook that runs inside the reset transaction.
- `Camavel.Telemetry.Redactor.add_pattern` and `with_patterns` register regular expressions whose matches are replaced in free text, exception messages, headers, and JSON strings.
- `camavel_sanctum` scaffolding with `Token` generation, checksums, SHA-256 hashing, the redacted `Plain.t` type, strict `Bearer` header parsing, and dual-dialect `Store` queries plus the first `personal_access_tokens` and `personal_access_token_events` migration.
- `Camavel.Mail.Outbox.claim_for_send` and `default_claim_stale_after_s` expose the timestamped outbox claim and its safe default stale timeout for operators and deterministic boundary tests.
- `Camavel_http.Webhook_sig` for Stripe-style `t=<timestamp>,v1=<hex-hmac-sha256>` headers, HMAC-SHA256 verification over the timestamp and raw body with one or more signatures, constant-time `Eqaf.equal` comparison, configurable timestamp tolerance, typed `400`/`401` error variants, and a `sign` helper for fixtures.
- `Camavel_http.Signed_url` for HKDF-HMAC-SHA256 temporary URLs over method, path, sorted query parameters, and expiry, with constant-time `Eqaf.equal` verification for local-disk storage and email links.
- `Camavel.Auth.Email_verification` for signed verification links, persistent resend throttling, idempotent `mark_email_verified_tx` updates on SQLite and PostgreSQL, and immediate session principal refresh.
- `camavel new --minimal` scaffolds framework-only migrations `0001..0005`, authentication pages, a clean localized home page, and no demo blog, post attachments, or team configuration while preserving the default Vue 3, TypeScript React, and Melange starter behavior.
- `Camavel_http.Accept_language.negotiate` parses `Accept-Language` q-values, exact locale matches, same-language regional fallbacks, wildcards, and specific exclusions with deterministic fallback to `en_US`.
- `Camavel_http.Mime_sniff.image_dimensions` reads PNG, JPEG, and WebP dimensions from headers without decoding pixels, and multipart image uploads enforce configurable `max_image_width` and `max_image_height` caps with bounded 64 KiB header buffering.

## [0.1.1] - 2026-12-07

### Fixed

- Raised the `postgresql` lower bound in `camavel_db.opam` and `camavel.opam` from `>= 5.2.0` to `>= 5.4.0` to match the `Postgresql.connection` API used by `camavel_db`.
- Defined `_GNU_SOURCE` in `packages/camavel_db/shim/pg_bytecode_shim_stubs.c` so `RTLD_DEFAULT` resolves cleanly on older glibc distributions such as CentOS 9.
- Made `packages/camavel/test/test_cache_tiers.ml` and `packages/camavel/test/test_schedule_cron.ml` pass in minimal containers without system `tzdata` (`/usr/share/zoneinfo`).

## [0.1.0] - 2026-12-07

### Added

- Bounded lower and upper SemVer constraints across all twelve generated `.opam` manifests (ten default MIT packages plus isolated `camavel_driver_s3` and `camavel_driver_smtp` overlays) with unified `georgebuilds/camavel` metadata and `opam lint --strict --warnings=@1..99` verification.
- `Camavel.Version.release_tag`, `Camavel.Version.vcs_commit_id`, and `Camavel.Version.resolve_watermark` for annotated-tag `dune subst` release watermarks while keeping working-tree defaults at `0.1.0`.
- `scripts/check-opam-matrix.py` verifying `.opam` generation parity, strict `opam lint`, explicit SemVer bounds, three-way `.opam.locked` version parity, acyclic package DAG and zero-PPX server boundaries, `.mli` API surface baseline (`docs/reference/opam-manifest.json`), ephemeral annotated-tag `dune subst`, and read-only `OPAMREADONLY=1` opam solver dry-runs.
- `docs/reference/compatibility.md` and `docs/guide/upgrading.md` synchronized at build time with live toolchain pins and workspace lockfile counts.

### Changed

- `camavel new` (both default Vue 3 + TypeScript and `--melange` React modes) now emits `(generate_opam_files true)`, bounded `(>= 0.1.0) (< 0.2.0)` framework dependencies, and a lint-clean `<app>.opam` manifest.
- `camavel doctor` now enforces Dune `3.25.x` (`>= 3.25.0 < 3.26.0`) alongside OCaml `5.5.x`, `ocamlformat 0.30.0`, Node `>= 22.0.0`, SQLite `>= 3.35.0`, and PostgreSQL `>= 16.0`.

## [0.1.0] - Pre-1.0 Alpha

### Added

- Ten core MIT workspace packages (`camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel_inertia_melange`, `camavel`, `camavel_test`, `camavel_cli`) and two isolated optional driver overlays (`camavel_driver_s3`, `camavel_driver_smtp`).
- Direct-style OCaml `5.5.2` + Eio `1.6` handlers over explicit `Camavel.Env.t` capability records and cancellation-safe `Camavel_db.Tx.t` transactions across SQLite 3 WAL and PostgreSQL 16.
- Access-indexed GADT router, dual-mode `Camavel_shared.Contract.t` schemas with TypeScript and Melange interpreters, Inertia v3 + Vue 3 / Melange React frontends, and zero-PPX `Camavel_html` + HTMX views.
- SQL-first migrations with advisory locks, checksum ledger, `migrate:check-drift`, and live PostgreSQL `db:check`.
- Authentication (Argon2id on `Eio.Executor_pool.t`, database sessions, throttling, password resets), applicative validation, `Patch.t` partial updates, pure `Camavel.Gate` authorization, streaming multipart uploads with local storage and S3 SigV4 overlay, typed mail with local capture and SMTP/HTTP overlay, durable job queues, cron scheduler, tiered caching, structured telemetry, and production Docker + Caddy deployment templates.
