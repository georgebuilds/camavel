---
title: Authentication and sessions
description: "Camavel Argon2id Executor_pool password hashing, legacy hash upgrades, pure-OCaml TOTP 2FA, signed email verification links, database-backed Session_store with fixation rotation, SHA-256 password reset tokens, persistent auth throttling, and Auth_harness."
---

# Authentication and sessions

Camavel ships a full-stack account and session authentication layer built around multicore OCaml 5 domains, hashed server-side sessions, constant-time token verification, and persistent database rate buckets. Every primitive works identically on zero-Docker SQLite 3 WAL and canonical PostgreSQL 16.

## Core security invariants

Authentication in Camavel enforces five load-bearing invariants by default:

1. **Off-loop password hashing:** Argon2id hashing and verification execute inside `Eio.Executor_pool.t` (`env.executor_pool`), never on an Eio accept or request fiber and never while holding a pooled database connection inside `Camavel_db.Tx.t`.
2. **Hashed bearer secrets at rest:** Both session cookies (`sessions.id`) and password reset links (`password_reset_tokens.token_hash`) store only 64-character lowercase hex SHA-256 digests in the database so a read-only SQL leak does not expose live bearer credentials.
3. **Session fixation protection:** Registration, sign-in, password reset, and sign-out rotate both the session identifier and the CSRF secret (`Session.regenerate ~rotate_csrf:true` or `Session.invalidate`), atomically deleting retired `sessions.id` digests.
4. **Anti-enumeration parity:** Sign-in runs a full Argon2id verification against a startup-computed `dummy_hash` when an email is unknown, and password-reset requests return the same response shape whether or not an account exists.
5. **Constant-time comparisons and redaction:** Derived Argon2id tags, reset token hashes, and CSRF digests compare with `Eqaf.equal`. Formatters for `Password.encoded_hash` (`<ARGON2ID_HASH>`), `Reset_token.raw_token` (`<REDACTED>`), and `Session.Codec.codec` (`<REDACTED>`) redact sensitive values automatically.

## Argon2id password hashing on `Executor_pool`

`Camavel.Auth.Password` implements PHC-formatted Argon2id v1.3 (`$argon2id$v=19$m=19456,t=2,p=1$...`) using `Password.owasp_production` (`m_cost_kib = 19_456`, `t_cost = 2`, `parallelism = 1`, `hash_len = 32`, `salt_len = 16` from `Mirage_crypto_rng.generate`).

- `Password.validate_plain` enforces `12` to `128` UTF-8 bytes without silently truncating Unicode characters or spaces, and rejects NUL bytes.
- `Password.hash` and `Password.verify` require `~pool:Eio.Executor_pool.t` and submit work via `Eio.Executor_pool.submit_exn pool ~weight:1.0`.
- `Password.verify_user_or_dummy` executes a real `Executor_pool` Argon2id verification against `dummy_hash` when `stored_hash` is `None`, returning `false` with matching latency.
- `Password.needs_rehash` is a pure check returning `true` when an encoded hash uses weaker cost parameters or a non-Argon2id format, enabling `Camavel.Auth.login` to transparently rehash legacy passwords on sign-in.
- Optional `?legacy_verifier:(pool:Eio.Executor_pool.t -> encoded:string -> string -> bool)` on `Camavel.Auth.create` lets applications migrating from legacy stacks (such as Laravel `$2y$` bcrypt hashes) verify existing non-Argon2id hashes off-loop on `env.executor_pool` without adding legacy C libraries to core `camavel`. When `legacy_verifier` returns `true`, `Camavel.Auth.login` immediately rehashes the plaintext password to OWASP Argon2id via `Password.rehash_verified` and persists it through `repo.update_password_hash`; when it returns `false`, a dummy Argon2id verification still runs to preserve anti-enumeration timing parity.

The full starter pipes the result of `Auth.create` through `Camavel.Auth.with_password_rehash Models.Accounts.rehash`. This callback updates the hash only when the account still has the hash verified at login. For custom repositories, use the same hook with an atomic conditional update matching both the user ID and `expected`. Without the hook, the existing `update_password_hash` callback cannot distinguish an automatic upgrade from an explicit reset.
- On Linux, `camavel.argon2_preload` prevents `ld --as-needed` from dropping `libargon2` symbols in both native and bytecode builds.

```ocaml check
let verify_and_check_upgrade
    ~(pool : Eio.Executor_pool.t)
    ~(dummy_hash : Camavel.Auth.Password.encoded_hash)
    ~(stored_hash : string option)
    (plaintext : string) : bool * bool =
  let matched =
    Camavel.Auth.Password.verify_user_or_dummy ~pool ~dummy_hash ~stored_hash
      plaintext
  in
  let should_upgrade =
    match stored_hash with
    | Some h when matched ->
        Camavel.Auth.Password.needs_rehash
          ~target_cost:Camavel.Auth.Password.owasp_production h
    | _ -> false
  in
  (matched, should_upgrade)
```

## Pluggable sessions and fixation rotation

`Camavel_http.Session_store` supports three interchangeable drivers selected by `SESSION_DRIVER`:

| `SESSION_DRIVER` | Constructor | Storage model | Best use case |
| --- | --- | --- | --- |
| `database` (default) | `Session_store.database ~pool` | 64-hex CSPRNG cookie token; SHA-256 digest in `sessions.id` | Production multi-node apps, immediate logout and password-reset revocation |
| `cookie` | `Session_store.cookie_aead ~codec` | ChaCha20-Poly1305 AEAD encrypted cookie (`<= 4096` bytes) | Stateless deployments without server-side session rows |
| `memory` | `Session_store.in_memory` | Process-local table | Fast isolated unit and feature tests |

With `SESSION_DRIVER=database` and `SESSION_DRIVER=cookie`, `Session_store.ttl_policy` enforces both sliding idle timeouts and non-sliding absolute lifetimes measured from `created_at`:

- Standard sessions: `idle_ttl_s = 7_200` (2 hours) capped by `absolute_ttl_s = 86_400` (24 hours).
- `remember_me` sessions: `remember_idle_ttl_s = 2_592_000` (30 days) capped by `remember_absolute_ttl_s = 2_592_000` (30 days).

On every privilege transition, `Camavel.Auth` calls `Session.regenerate ~rotate_csrf:true session` (or `Session.invalidate session` on sign-out). When `Session_store.Middleware.wrap` persists the response, it drains `Session.drain_retired_token_hashes session` and deletes all retired `sessions.id` rows inside `Camavel_db.Tx.transaction` before upserting the newly issued digest. Refreshes only update existing entries, so a response finishing after logout cannot recreate the removed entry. For Redis, [wire the password reset hook](./redis-and-valkey.md#wiring-cache-sessions-rate-limiting-and-realtime) to revoke sessions outside SQL.

## Password resets and anti-enumeration

`Camavel.Auth.Reset_token` manages single-use password resets over the `password_reset_tokens` table:

- `Reset_token.issue_tx` marks any prior unconsumed tokens for the user as consumed, draws 32 CSPRNG bytes encoded as a 43-character unpadded URL-safe Base64 `raw_token`, stores only `Reset_token.token_hash_sha256 raw_token` (`64` hex characters), and sets a default 60-minute expiry (`default_ttl_s = 3_600`).
- `Camavel.Auth.request_password_reset` runs a constant-shape dummy digest step when an email address is unknown and returns `Ok None` so the controller displays an identical confirmation message without revealing whether the account exists.
- `Reset_token.verify_and_consume_tx` runs an explicit `Eqaf.equal` digest check and executes an atomic conditional `UPDATE password_reset_tokens SET consumed_at = ? WHERE id = ? AND consumed_at IS NULL AND expires_at > ?`.
- `Camavel.Auth.reset_password` hashes the replacement password on `env.executor_pool` before opening the database transaction, then atomically consumes the token, updates `users.password_hash`, calls `Session_store.revoke_user_sessions_tx` to sign out all other devices, runs the optional reset hook, and rotates the caller's session and CSRF secret.
- `Camavel.Auth.request_password_reset ~on_issued` runs `on_issued` inside the transaction that stores the token. Queue the reset message there with `Camavel.Mail.queue_checked` instead of sending it from the request handler. The starter does this, so a [running queue worker](/v0.3/guide/mail-and-capture#send-mail-in-production) is required to deliver reset messages in production.

## Credential checks without a session

`Camavel.Auth.authenticate` is the credential check extracted from `Auth.login`. It normalizes the email, enforces the same per-IP, per-account, and global per-account throttle buckets, verifies the password with dummy-hash timing parity, clears the per-account bucket on success, and transparently rehashes legacy hashes. It returns the verified `Auth.account_record` and does not read or mutate a session. `Auth.login` calls it and then performs the session regeneration and principal binding, so the two paths cannot drift apart. The password exchange route planned for the token package reuses this function.

The optional `?on_password_reset` callback on `Camavel.Auth.create` runs inside the transaction that consumes the reset token, updates the password hash, and revokes the user's sessions. If the callback raises, the whole reset rolls back. Applications that own bearer tokens pass a callback that revokes them here, so a password reset and token revocation commit or roll back together. The full starter uses this callback to revoke the account’s outstanding Sanctum tokens and record their audit events.

```ocaml
let auth =
  Camavel.Auth.create ~env ~repo
    ~on_password_reset:(fun tx ~user_id:_ -> ignore tx)
    ()
```

## Signed email verification (`Camavel.Auth.Email_verification`)

`Camavel.Auth.Email_verification` closes the gap between an authenticated principal and Camavel's compile-time `Router.verified` guard. It issues absolute verification links through `Camavel_http.Signed_url`, binding the HTTP `GET` method, configured verification path (default `/email/verify`), account user ID, current email address, sorted query parameters, and a default 60-minute expiry. The URL signature uses HMAC-SHA256 with a dedicated HKDF-SHA256 subkey derived from `APP_KEY` (`context = "camavel.signed_url.v1"`), and verification compares raw 32-byte MACs with `Eqaf.equal`.

- `Email_verification.issue` creates the initial post-registration link without charging a resend bucket and returns `None` for an already verified principal.
- `Email_verification.resend` requires an authenticated session and charges persistent `per_ip` and `per_account` buckets through `Auth.Throttle.check_many`. Defaults are 10 resends per IP and 3 per account per 900 seconds. Use `Auth.Throttle.with_retry_after_headers` or `Auth.Throttle.json_429_response` for the `429` response.
- `Email_verification.verify` requires an authenticated session, validates the signature and expiry, binds the signed account and email to that session, and rejects cross-account or altered links. Register its consumption handler as an authenticated `GET` route and the resend handler as an authenticated, CSRF-protected `POST` route.
- `Email_verification.mark_email_verified_tx` atomically applies `email_verified_at = COALESCE(email_verified_at, now)` on both SQLite and PostgreSQL. Valid replay is therefore idempotent and preserves the original timestamp. `verify` refreshes the in-request session principal immediately, so `Session.Verified_principal.of_principal` and subsequent `Router.verified` checks observe the persisted timestamp without requiring a new login.

Treat verification links as bearer credentials: do not log their `signature` query values, use HTTPS in production, and send responses with `Cache-Control: no-store, private`. The signed query includes the account email so that a link cannot be replayed after the session moves to another account or email address.

```ocaml check
let make_verification_flow (env : Camavel.Env.t) =
  Camavel.Auth.Email_verification.create ~env ()

let resend_verification
    (flow : Camavel.Auth.Email_verification.t)
    ~(session : Camavel_http.Session.t)
    ~(client_ip : string) =
  Camavel.Auth.Email_verification.resend flow ~session ~client_ip

let consume_verification
    (flow : Camavel.Auth.Email_verification.t)
    ~(session : Camavel_http.Session.t)
    (req : Camavel_http.Request.t) =
  Camavel.Auth.Email_verification.verify flow ~session req
```

## Persistent auth throttling (`429`)

`Camavel.Auth.Throttle` persists fixed-window counters in `auth_rate_buckets` so rate limits hold across restarts and worker processes. Raw client IP addresses and probed email addresses are never stored in plaintext: `Throttle.derive_bucket_key` hashes each normalized subject with HMAC-SHA256 using a dedicated subkey derived from `APP_KEY` (`context = "camavel.auth.throttle.v1"`).

Per-IP limits count an IPv6 client by its `/64` network, because one client normally controls every address in it. IPv4 addresses are counted individually. The HTTP rate limiter (`Rate_limit.Key_by.ip`) and the API token failure limit use the same rule, and `Camavel_http.Trusted_proxy.throttle_key` applies it in your own limiters.

Default `Throttle.default_policy` limits:

| Scope | Rule field | Default limit | Window |
| --- | --- | --- | --- |
| `login:ip` | `login_per_ip` | `20` attempts | `60` s |
| `login:acct` | `login_per_account` | `5` attempts | `300` s |
| `register:ip` | `register_per_ip` | `10` attempts | `300` s |
| `reset_req:ip` | `reset_request_per_ip` | `10` attempts | `900` s |
| `reset_req:acct` | `reset_request_per_account` | `3` attempts | `900` s |
| `reset_consume:ip` | `reset_consume_per_ip` | `10` attempts | `900` s |
| `email_verify:ip` | `Email_verification.default_throttle_policy.per_ip` | `10` resends | `900` s |
| `email_verify:acct` | `Email_verification.default_throttle_policy.per_account` | `3` resends | `900` s |

When a bucket is exceeded, `Throttle.hit` returns ``Error (`Rate_limited { scope; retry_after_s })``. `Throttle.json_429_response` and `Throttle.with_retry_after_headers` emit HTTP `429 Too Many Requests` with `Retry-After: <seconds>`. In `Camavel.Auth.login`, `login_per_account` is keyed on `(client_ip, email)` (with a separate high global per-account credential-stuffing ceiling) and failed attempts only are charged so an unauthenticated attacker from another IP cannot lock out a legitimate user's account; successful sign-in calls `Throttle.clear_bucket` on the `(client_ip, email)` bucket.

## TOTP two-factor authentication (`Camavel.Auth.Totp`)

`Camavel.Auth.Totp` provides pure-OCaml RFC 6238 TOTP primitives with zero extra third-party dependencies:

- **Base32 secrets:** `Totp.generate_secret` draws 20 CSPRNG bytes (160 bits) into an opaque `Totp.secret` (redacted as `<REDACTED>` by `Totp.pp_secret`), paired with strict RFC 4648 `Totp.base32_encode`, `Totp.base32_decode`, `Totp.secret_to_base32`, and `Totp.secret_of_base32`. Encrypt stored Base32 secrets at rest with `Camavel.Crypto.Field_aead`.
- **RFC 6238 verification and replay protection:** `Totp.default_config` uses HMAC-SHA1, 6 digits, a 30-second step, and a configurable `+-1` step drift window (`window = 1`, accepting offsets `-1, 0, +1`). `Totp.verify_at_step` evaluates every step in the window with `Eqaf.equal` without short-circuiting and accepts `?last_used_step` to block same-step replay.
- **Provisioning URIs:** `Totp.otpauth_uri` formats percent-encoded `otpauth://totp/<issuer>:<account>?secret=...&issuer=...&algorithm=...&digits=...&period=...` URIs suitable for QR rendering.
- **One-time recovery codes:** `Totp.generate_recovery_codes` mints 8 distinct 80-bit CSPRNG recovery codes paired with 64-hex SHA-256 `recovery_code_hash` digests. `Totp.verify_recovery_code` and `Totp.consume_recovery_code` compare digests across the entire stored list using `Eqaf.equal` without short-circuiting and return the remaining digests after consuming a match.

```ocaml check
let enroll_and_verify_totp
    ~(app_key : Camavel.Secret.t)
    ~(user_id : string)
    ~(email : string)
    ~(now : Ptime.t) =
  let cipher =
    Camavel.Crypto.Field_aead.create ~app_key
      ~purpose:"users.two_factor_secret" ()
  in
  let secret = Camavel.Auth.Totp.generate_secret () in
  let encrypted_secret =
    Camavel.Crypto.Field_aead.encrypt cipher ~aad:user_id
      (Camavel.Auth.Totp.secret_to_base32 secret)
  in
  let uri =
    Camavel.Auth.Totp.otpauth_uri ~issuer:"Acme" ~account:email ~secret ()
  in
  let code = Camavel.Auth.Totp.generate ~secret ~now () in
  let matched_step = Camavel.Auth.Totp.verify_at_step ~secret ~now code in
  let recovery_pairs = Camavel.Auth.Totp.generate_recovery_codes () in
  let stored_hashes = List.map snd recovery_pairs in
  let first_code =
    Camavel.Auth.Totp.expose_recovery_code (fst (List.hd recovery_pairs))
  in
  let consumed =
    Camavel.Auth.Totp.consume_recovery_code ~stored_hashes first_code
  in
  (encrypted_secret, uri, matched_step, consumed)
```

### Record the algorithm of each enrolment

From 0.4.0, `Totp.Enrolment` keeps a secret together with the algorithm, digits, and period that the user's authenticator app uses. Store the value of `Enrolment.to_storage` instead of the secret alone, in the same encrypted text column. It has the form `v1:SHA1:6:30:<Base32 secret>`.

`Enrolment.of_storage` also reads a Base32 secret alone, as SHA-1 with 6 digits and 30 seconds (`Totp.legacy_config`). You do not need a migration if your application stored Base32 text and used these default settings. If it passed another `~config`, read [Secrets with other settings](#secrets-with-other-settings) first. If it stored the raw bytes of the secret, read [Secrets stored as raw bytes](#secrets-stored-as-raw-bytes). Otherwise those users cannot sign in. Calls to `Totp.verify_at_step` with a stored secret work as before.

Code that reads the column with `Totp.secret_of_base32` cannot read the new form. Deploy `Enrolment.of_storage` to every server before you store the first new enrolment. After that, do not roll back to a release without it, because users with a new enrolment could not sign in. Keep the new reader in the release that you roll back to, and stop only the writing of the new form. Also stop new enrolments with settings that the old form cannot express. For example, if the old form means SHA-1, do not offer SHA-256 until you write the new form again.

```ocaml check
let sign_in_with_totp
    ~(cipher : Camavel.Crypto.Field_aead.t)
    ~(user_id : string)
    ~(encrypted_enrolment : string)
    ~(last_used_step : int64 option)
    ~(now : Ptime.t)
    (code : string) =
  let module Enrolment = Camavel.Auth.Totp.Enrolment in
  match
    Camavel.Crypto.Field_aead.decrypt cipher ~aad:user_id encrypted_enrolment
  with
  | Error err -> Error (Camavel.Crypto.Field_aead.error_to_string err)
  | Ok stored -> (
      match Enrolment.of_storage stored with
      | Error err -> Error (Enrolment.storage_error_to_string err)
      | Ok enrolment ->
          Ok (Enrolment.verify_at_step ?last_used_step ~now enrolment code))
```

`Ok (Some step)` means that the code is correct. [Store the step](#store-the-used-step) before you sign the user in. `of_storage` errors do not contain any part of the stored value, so they are safe to log.

`of_storage` accepts short secrets, as `Totp.secret_of_base32` does, so that existing users can still sign in. Use `Totp.generate_secret` for new enrolments. It creates 20 random bytes by default and at least 16.

### Store the used step

Save the step with one atomic update. A user who has not used a code yet has no stored step, so the update must accept `NULL` as well as a lower step:

```sql
UPDATE totp_enrolments
SET last_used_step = :used_step
WHERE id = :enrolment_id
  AND (last_used_step IS NULL OR last_used_step < :used_step);
```

- Sign the user in only if this changed exactly one row. If it did not change a row, another request used this code or a later one, or the enrolment was replaced. Refuse the sign-in.
- `:enrolment_id` is the row whose secret you checked. Give each enrolment a new ID, so that a code for an old secret cannot change the step of a new one.
- After that, all steps up to the stored one are refused, also a code for an earlier step that was not used. The same digits can be correct again in a later step outside the window that you checked, because each step has its own code.

### Secrets with other settings

A stored secret alone does not show which settings it belongs to. If your application used another algorithm, digits, or period, keep them for these rows. This example is for an application that used SHA-256 and 8 digits:

```ocaml check
let read_enrolment (stored : string) =
  let module Totp = Camavel.Auth.Totp in
  if String.contains stored ':' then
    Result.map_error Totp.Enrolment.storage_error_to_string
      (Totp.Enrolment.of_storage stored)
  else
    match Totp.secret_of_base32 stored with
    | Error _ -> Error "The stored TOTP secret is malformed"
    | Ok secret ->
        (* The settings that the application used for its earlier rows. *)
        Ok
          (Totp.Enrolment.create ~algorithm:Totp.Sha256 ~digits:8 ~period_s:30
             secret)
```

Use it instead of `of_storage`. The `:` is a safe sign here, because Base32 text cannot contain it. It does not work for raw bytes.

You can also write `Enrolment.to_storage` of its result back to each earlier row, encrypted as before, after every server has the new reader. The update must apply only if the row still has the encrypted value that you read. When every row has the new form, `of_storage` alone is sufficient.

Keep the last used step of each user as it is, also when you rewrite a row. The window is not stored. If your application used another window, continue to pass it, as `~window`.

### Secrets stored as raw bytes

If you encrypted the raw bytes from `Totp.secret_to_raw_bytes`, do not look at the decrypted bytes to find the format. A random secret can start with the same bytes as `v1:`, and that user could then not sign in. Record the format of each row outside the secret:

1. Add a column for the format. Its default must say that the row has raw bytes, so that it is correct for the existing rows and for rows that the old release still inserts.
2. Deploy a reader that uses only this column to choose. For raw bytes, use `Totp.secret_of_raw_bytes` and `Enrolment.create` with the settings that your application used. For the new form, use `Enrolment.of_storage`.
3. After every server has that reader, store new enrolments in the new form, and set the column in the same statement.

A writer that replaces the secret in an existing row must always set the column too. The old release does not do this, so insert a new row for each enrolment while it can still run.

If you then convert the earlier rows, change the secret and the format in one statement that applies only if the row still has the format and the encrypted value that you read. Otherwise, the conversion could overwrite a secret that the user replaced in the meantime. For example, with the columns `secret_format` and `secret`:

```sql
UPDATE totp_enrolments
SET secret = :converted, secret_format = 'v1'
WHERE id = :id AND secret_format = 'raw' AND secret = :read_value;
```

If it does not change a row, read the row again and do not write the earlier value. Keep the same secret bytes, the original algorithm, digits, and period, and the last used step. Without a format column, you can only convert all rows while sign-in and enrolment are stopped, before the first row is written in the new form.

### Offer SHA-256

SHA-1 is the default, and it is the right choice for most applications. HMAC-SHA-1 is not affected by the known collision attacks on SHA-1, and some authenticator apps ignore the algorithm in the QR code. Such an app shows normal codes that always fail if the server expects SHA-256.

If you need SHA-256, offer it and let the first code show what the app does. `Enrolment.confirm` checks that code with the offered algorithm and with SHA-1, and returns the enrolment to store:

```ocaml check
let offer_sha256 ~(email : string) =
  let module Totp = Camavel.Auth.Totp in
  let offered =
    Totp.Enrolment.create ~algorithm:Totp.Sha256
      (Totp.generate_secret ~bytes_len:32 ())
  in
  (offered, Totp.Enrolment.otpauth_uri ~issuer:"Acme" ~account:email offered)

let confirm_enrolment ~(now : Ptime.t) offered (code : string) =
  match Camavel.Auth.Totp.Enrolment.confirm ~now offered code with
  | None -> Error "The code is not correct. Enter the next code from your app."
  | Some (enrolment, used_step) ->
      Ok (Camavel.Auth.Totp.Enrolment.to_storage enrolment, used_step)
```

- The secret has 32 bytes here, because RFC 6238 recommends a secret as long as the hash. The default of 20 bytes fits SHA-1. Both lengths work with both algorithms.
- Limit the attempts for each user, for example with `Throttle.hit`. With the default window, `confirm` accepts up to six different codes, compared with up to three for one algorithm. Count the attempts for sign-in codes too.
- Store the enrolment that `confirm` returns, not the one you offered. It records SHA-1 when the app ignored SHA-256. `confirm` does not detect an app that also ignores the digits or the period, so keep the defaults for those.
- Use up the pending offer and save the enrolment with `used_step` in one transaction, as shown below. The stored step then refuses the confirmation code for sign-in, for all matching steps of the window that was checked.
- Do not turn on two-factor authentication for the user before `confirm` succeeds. Until then, keep the offered enrolment on the server and encrypted, because it contains the secret.
- Use `confirm` only for enrolment. `Enrolment.verify_at_step` checks a sign-in code with the recorded algorithm only.
- In rare cases a code is correct for both algorithms. `confirm` refuses it, and the user needs to enter a later code.

This transaction saves a confirmed enrolment. `user_id` is unique in `totp_enrolments`:

```sql
BEGIN;
DELETE FROM totp_offers
WHERE id = :offer_id AND user_id = :user_id;
-- Continue only if this deleted exactly one row. Otherwise roll back.
INSERT INTO totp_enrolments (id, user_id, secret, last_used_step)
VALUES (:enrolment_id, :user_id, :encrypted_enrolment, :used_step);
COMMIT;
```

If two requests confirm the same offer, only the first one deletes it. The second must not write anything, because a sign-in can already have stored a later step, and an overwrite would move the step back. To replace an existing enrolment, delete it in the same transaction, after the offer.

The starters do not have these tables. The names are examples.

## Migration `0005` and `Auth_harness`

Migration `0005_create_password_resets_and_auth_throttles.sql` (paired with `0005_create_password_resets_and_auth_throttles.sqlite.sql`) creates `password_reset_tokens` (with `ON DELETE CASCADE` to `users`, a 64-character `CHECK` constraint on `token_hash`, and indexes on `user_id` and `expires_at`) and `auth_rate_buckets` (with `attempts >= 0` and an index on `reset_at`).

For fast, deterministic feature tests, `Camavel_test.Auth_harness` provides:

- `Auth_harness.fast_password_cost` (`m_cost_kib = 1_024`, `t_cost = 1`, `parallelism = 1`), exercising the exact same PHC parser, `Executor_pool` dispatch, and `Eqaf.equal` path as production without slowing down test suites.
- `Auth_harness.acting_as`, which creates a persisted session in `Session.Store.t` and seeds both the session cookie and `XSRF-TOKEN` into `Camavel_test.Test_client.t`.
- `Auth_harness.extract_reset_token_from_mail`, which parses the `token=` query parameter directly from a captured reset email.

```ocaml check
let configure_database_sessions_and_throttle
    ~(pool : Camavel_db.Pool.t)
    ~(app_key : Camavel.Secret.t)
    ~(now : Ptime.t)
    ~(email : string) =
  let _store : Camavel_http.Session.Store.t =
    Camavel_http.Session_store.database ~pool
      ~policy:Camavel_http.Session_store.default_ttl_policy
      ~cookie_name:"camavel_session" ()
  in
  let _fast_cost : Camavel.Auth.Password.cost =
    Camavel_test.Auth_harness.fast_password_cost
  in
  let bucket_key =
    Camavel.Auth.Throttle.derive_bucket_key ~app_key ~scope:"login:acct"
      ~subject:email
  in
  let check =
    Camavel.Auth.Throttle.hit pool ~app_key ~now
      ~rule:Camavel.Auth.Throttle.default_policy.login_per_account
      ~subject:email
  in
  (bucket_key, check)
```

Continue with [Chapter 2: Accounts and session auth](/v0.3/tutorial/02-accounts-and-auth) and [Environment variables](/v0.3/reference/configuration).
