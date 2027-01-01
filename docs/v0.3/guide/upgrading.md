---
title: Upgrading and dependency pins
description: "Step-by-step checklists for upgrading Camavel apps across 0.1.x, 0.2.0, and 0.3.0 releases, maintaining six-way .opam.locked parity, executing lockstep OCaml + Melange compiler upgrades, and cutting annotated release tags."
---

<script setup lang="ts">
import snapshotData from '../snapshot-data.json'
const pins = snapshotData.pins
</script>

# Upgrading and dependency pins

This guide covers routine application upgrades, six-way opam lockfile parity maintenance, lockstep OCaml + Melange minor compiler upgrades, post-upgrade database and contract verification, and cutting annotated release tags.

For the exact tested version matrix and support tiers, see [Compatibility and upgrade policy](/v0.3/reference/compatibility).

## 1. Upgrading a Camavel application across `0.1.x`, `0.2.0`, and `0.3.0` releases

1. **Read `CHANGELOG.md` first:** Check the target release section for any breaking `.mli` changes, new environment variables, or companion SQL migration notes.
2. **Inspect `Camavel.Version` at runtime:** Applications can inspect the compiled framework version, `release_tag`, `vcs_commit_id`, and `resolve_watermark` directly from `Camavel.Version`:

```ocaml check
let verify_release_metadata () =
  let current : string = Camavel.Version.current in
  let tag : string = Camavel.Version.release_tag in
  let commit : string option = Camavel.Version.vcs_commit_id in
  let resolved_ver, resolved_sha =
    Camavel.Version.resolve_watermark
      ~raw_version_num:"0.1.0"
      ~raw_commit_id:"0123456789abcdef0123456789abcdef01234567"
      ~fallback_version:"0.1.0"
  in
  let _ = (current, tag, commit, resolved_ver, resolved_sha) in
  assert (String.starts_with ~prefix:"v" tag)
```

3. **Update `dune-project` bounds and regenerate `<app>.opam`:**
   - For patch upgrades inside a minor line (for example `0.1.0` to `0.1.1`), existing bounds remain valid.
   - For minor upgrades (`0.1.x` to `0.2.0`), update each `camavel*` dependency in `dune-project` to `(and (>= 0.2.0) (< 0.3.0))`; for `0.2.x` to `0.3.0`, use `(and (>= 0.3.0) (< 0.4.0))`. Promote the generated `<app>.opam`:

```bash
opam exec -- dune build @install --auto-promote
opam lint --strict --warnings=@1..99 <app>.opam
```

4. **Refresh `<app>.opam.locked` and rebuild the switch:**

```bash
opam update
opam upgrade camavel camavel_cli --yes
opam lock . --lock-dir=.
opam exec -- dune build --profile=ci @all @melange @check @fmt
opam exec -- dune runtest
```

5. **Run `camavel doctor`:** Verify that local OCaml (`5.5.x`), Dune (`3.25.x`), `ocamlformat` (`{{ pins.ocamlformat }}`), SQLite (`>= {{ pins.sqliteEngineMin }}`), PostgreSQL (`>= {{ pins.postgres }}.0`), and Node (`>= 22.12.0`) meet the release floors:

```bash
camavel doctor --json
```

### Upgrading a `0.3.0` or `0.3.1` application to `0.3.2`

The dependency range `(and (>= 0.3.0) (< 0.4.0))` stays the same, and the public API is compatible. Applications own their generated code, so some fixes need the manual changes below.

Start with the packages. Update the list to match the Camavel packages that your application uses:

```bash
opam update
opam upgrade camavel camavel_cli camavel_test camavel_sanctum camavel_facture
```

**Required before you deploy to production**

1. **Install a mail transport.** The web server, queue worker, and scheduler now refuse to start in production without one, because mail was previously written to disk and recorded as sent. Follow [Send mail in production](/v0.3/guide/mail-and-capture#send-mail-in-production), including [Applications generated before `0.3.2`](/v0.3/guide/mail-and-capture#applications-generated-before-0-3-2), which lists the changes to `bin/main.ml` and `compose.prod.yaml`. To keep capturing mail in staging, set `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true`.
2. **Declare the add-ons.** Full (not `--minimal`) applications link `camavel_sanctum` and `camavel_facture`. Add both to the `depends` in `dune-project`, so that a clean installation finds them.
3. **Let the Stripe key read meters.** This applies only to restricted keys and metered subscriptions. Earlier releases stored the meter ID as `meter_event_name`; subscription syncs now store the event name, which they read from Stripe. Without the permission, syncs continue but the event name stays empty.

**Recommended for generated applications**

These steps ask you to compare files. Generate a reference application with the same name, the same frontend flag, and the new CLI, outside your project:

```bash
mkdir ../reference
camavel new ../reference/my-app --db sqlite
diff -ru app ../reference/my-app/app
```

4. **Queue password reset mail.** Move the reset message out of the request handler: pass `~on_issued` to `Camavel.Auth.request_password_reset` and call `Camavel.Mail.queue_checked ~app_key tx` there. Compare `request_password_reset` in `app/http/controllers/auth.ml`, `default_notify_password_reset` in `app/application.ml`, and the type of `notify_password_reset` in `app/http/context.ml` with the reference application. After this change, reset messages are delivered only while a worker processes the `mail` queue. The generated `compose.prod.yaml` already runs one. In development, the web process of a Vue or React application already processes queued jobs. For a Melange application, run `camavel queue:work --queue default,mail` next to `camavel dev`.
5. **Make automatic password-hash upgrades conditional.** This applies to every application with its own user repository, including generated ones. Pipe the result of `Camavel.Auth.create` through `Camavel.Auth.with_password_rehash`, and give it a function that updates the hash only while the stored hash still equals `expected`:

   ```sql
   UPDATE users SET password_hash = ? WHERE id = ? AND password_hash = ?
   ```

   The third parameter is `expected`. The reference application has this function as `Accounts.rehash` in `app/models/accounts.ml`. Without the change, automatic upgrades keep using `repository.update_password_hash`, as before.
6. **Send existing subscribers to plan management.** In `app/http/controllers/billing.ml`, check `Camavel_facture.Store.list_subscriptions_for_owner` before you start a subscription checkout, and redirect an owner who already has a subscription to `/settings/billing`.
7. **Connect password resets to Redis sessions.** Applications that keep sessions in Redis must pass `Redis_session_store.on_password_reset` to `Camavel.Auth.create`. See [Redis and Valkey](/v0.3/guide/redis-and-valkey).
8. **Attachment forms without JavaScript.** Compare `app/routes/web.ml` and `app/http/controllers/post_attachments.ml` with the reference application to accept plain HTML uploads.

9. **Build Vue applications without Melange.** `dune build` in a Vue application generated by an earlier CLI fails with `Library "melange" not found` unless Melange is installed. Add `(enabled_if %{lib-available:melange})` to the `melange.emit` stanzas in `shared/dune` and `test/melange_canary/dune`. The compile-fail tests still need Melange, so also add this line to the `depends` in `dune-project`:

   ```dune
   (melange (and :with-test (>= 7.0.1-55) (< 7.1.0)))
   ```

10. **Update the generated tests.** Some tests in `test/` check behavior that changed in this release: the owner name of a job claim, the token audit events, the `Allow` header, and starting in production without a mail transport. After steps 4 to 8, take the changed files from `test/` in the reference application.

**Behavior changes to check**

- **HTTP client credentials:** `Camavel_http.Client` with a `base_url` sends its default credentials only to that origin. If you call another host with the same client, pass the credentials on that request.
- **`HEAD` requests** without a `HEAD` route now run the `GET` route. `Allow` headers list `HEAD`.
- **Rate limits** count IPv6 clients by `/64` network, so clients in one network share a budget.
- **Stalled connections:** The server closes a connection when the client accepts no data for `IDLE_KEEPALIVE_TIMEOUT_SECONDS` (30 seconds by default).
- **Scheduler:** Tasks from different minutes can run at the same time, within `--max-concurrency`. Use `Without_overlapping` for tasks that must not overlap themselves.
- **Workflows:** An exception outside a step fails the run and compensates it immediately, instead of retrying it. `workflow:retry` finishes an unfinished rollback instead of continuing forward.
- **Redis sessions:** Requests receive `503` during a Redis outage instead of a new, signed-out session.
- **Realtime:** The in-memory broker discards the replay history of the least recently used channels without subscribers above 1,024.
- **Stripe checkout:** Starting a checkout can return an error when Stripe cannot confirm that an earlier session has expired. Show it as a temporary failure.
- **TLS redirects:** Without a canonical host, the plain HTTP listener redirects only to names on the loaded certificates. Other hosts, including requests to an IP address, receive `400`.
- **Mail inspector:** `/_dev/mail` refuses requests that arrive through a proxy or tunnel unless you pass `~allow_remote_dev:true`.

### Check social sign-in for `0.4.0`

These changes affect applications that use `camavel_driver_oauth` or `camavel_socialite`. The [changelog](https://github.com/georgebuilds/camavel/blob/main/CHANGELOG.md) lists the other changes of `0.4.0`.

#### ID tokens with several audiences

**Who is affected:** applications that use `camavel_driver_oauth` with a provider whose ID tokens name other audiences next to your client ID. Most providers do not do this. `camavel_socialite` is not affected.

**What you see:** sign-in fails with `Id_token_verification_failed Untrusted_audience`. The message says that the token names an untrusted audience. Earlier releases accepted such a token when its `azp` claim was your client ID.

**What to do:** before you upgrade, decode the payload of an ID token from each provider and look at `aud`. If it lists other values, and you trust them, add them to `~trusted_audiences` or `OAUTH_GOOGLE_TRUSTED_AUDIENCES`. See [Trust another audience](/v0.3/guide/oauth-social-login#trust-another-audience). If you do not know a value, ask your provider why it is there before you list it.

Code that matches every case of `Jwk_verify.verify_error` needs a new case, for example `| Untrusted_audience -> ...`. Code that builds a `Provider.config` record needs the field `trusted_audiences = []`.

#### Provider names

**Who is affected:** applications that use the name `google` or `github` for another provider, or one name for two providers.

**What you see:** the provider constructor returns an error, or `create` raises `Invalid_argument` with both providers in the message. See [Give each provider its own name](/v0.3/guide/oauth-social-login#give-each-provider-its-own-name) for the cases that Camavel cannot detect.

**What to do:** if the provider is Google or GitHub itself, use `Provider.google` or `Provider.github`. The name stays the same. Every other provider needs its own name, also GitHub Enterprise next to github.com. Then correct the stored accounts. `oauth_identities` does not contain the issuer, so first decide which case you have:

- **The name always belonged to one provider.** Use this case only if you know that the name had the same issuer on every instance, for the whole time. Then all rows belong to that provider. Move them to its new name, for example `acme`.
- **The name belonged to two providers, or you are not sure.** The same subject can exist at both providers, and both people could then use one account. This also applies if you now remove one of the two providers. Disable all rows: move them to a name that no provider uses, for example `disabled-google`.

##### Move the rows to another name

1. Stop all instances of the application, so that a sign-in that is still in progress cannot write a row. Make a backup.
2. Choose a new name that is not in use. Search for it in the configuration of every application that uses this database, also in the code. The script checks that the table does not contain it. If you disable rows, never give this name to a provider.
3. Save this script as `move-identities.sql`, and replace both names:

```sql
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities WHERE provider = 'google';

INSERT INTO upgrade_check SELECT 'there are rows to move',
  EXISTS (SELECT 1 FROM affected);
INSERT INTO upgrade_check SELECT 'the new name is not in use',
  NOT EXISTS (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');

UPDATE oauth_identities SET provider = 'disabled-google'
WHERE id IN (SELECT id FROM affected)
  AND NOT EXISTS
    (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');
INSERT INTO upgrade_check SELECT 'every row has the new name',
  (SELECT count(*) FROM affected) =
  (SELECT count(*) FROM oauth_identities WHERE provider = 'disabled-google');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

4. Run it so that the first error stops it. Without these options, both programs continue after an error, and SQLite could then store a part of the changes:

```bash
psql -v ON_ERROR_STOP=1 -f move-identities.sql "$DATABASE_URL"   # PostgreSQL
sqlite3 -bail app.db < move-identities.sql                       # SQLite
```

If a check fails, the program reports a failed `CHECK` constraint, and the database does not change. If the new name is in use, choose another one.

5. [End the sessions](#end-the-sessions) that are not in the `sessions` table.
6. Check that `SELECT count(*) FROM oauth_identities WHERE provider = 'google'` returns `0`. Then start only instances with the new names.

If you go back to an earlier release, keep social sign-in with these providers off. With the old names, it would mix the accounts again. A restart is not a correction either: Camavel remembers names only until the process ends, and the stored rows do not change.

##### End the sessions

A session stays valid when its identity changes. A person who reached the account of somebody else through a shared name or a shortened ID therefore stays signed in. End the sessions of every account that such an identity could open, also when you know the owner and the identity stays. The script does this for the `sessions` table of the starters. If you store sessions in another place, do it there while the application is stopped:

- **Redis or Valkey:** call `Redis_session_store.revoke_user_sessions` for each `user_id`.
- **`SESSION_DRIVER=cookie`:** the server cannot end the session of one user. Change the key of the cookie codec, which ends all sessions. In the starters, it comes from `APP_KEY`, so check first what else depends on that key.
- **Another store:** end all sessions if you cannot find them by user.

Also end all sessions if identities were unlinked while the name was shared, because the table does not show those accounts any more.

Then look at what a wrong sign-in could have changed in each of these accounts: API tokens, other linked providers, the email address, and the password.

##### Enable a disabled account again

The users keep their accounts, but must prove that they own both the account and the provider user:

1. The user signs in with a password, or resets it with a link to the verified email address of the account. This also works for an account that was created by social sign-in. If the email address or the password changed while the name was shared, check first who changed it.
2. The user links the provider with `Link_existing_account`, under its new name.
3. You delete the disabled row of that user.

Do not move a disabled row back. The date, the email address, a list of the provider's users, and an old sign-in log do not prove who owns it. Such a log shows which account the earlier release opened, and that can be the wrong one.

With `Auto_link_verified_only`, a provider sign-in with the same verified email address links the account without the first step. Use `Require_explicit_link` until the disabled rows are gone, unless you trust the email addresses of each provider. If two people used one account, decide with its owner what happens to the data.

#### Keys with the same key ID

**Who is affected:** applications that use `camavel_driver_oauth` with a provider that publishes more than four usable keys of one type with the same `kid`. We do not know of such a provider.

**What you see:** sign-in fails with `Id_token_verification_failed Invalid_signature` when one of the later keys signed the token.

**What to do:** look at the key set of your provider. If it has such keys, ask the provider to give each key its own `kid`. See [Keys with the same key ID](/v0.3/guide/oauth-social-login#keys-with-the-same-key-id).

#### Subject identifiers

**Who is affected:**

- Users whose ID from a `userinfo_endpoint` starts or ends with a space or a line break. Google and GitHub do not send such IDs. With `camavel_driver_oauth`, this is only possible for a configuration with `require_oidc_id_token = false`.
- Applications that use `camavel_socialite` with a `Standard_oidc` provider, including Google, that sends an ID token. Its `sub` must now be exactly the same string as the `sub` of the UserInfo response.

**What you see:** earlier releases stored the ID without the outer whitespace, and now the exact value is used. An affected user gets a new, empty account, or an error that asks them to sign in first because the email address exists. The log has a warning for each such sign-in. It names the provider and does not contain the ID. If the two `sub` values are different or not strings, if one is repeated, or if the ID token cannot be read, sign-in fails with `Userinfo_failed`. An `id_token` that is empty, `null`, or not a string gives `Token_exchange_failed`. If your provider sends such a value because it does not support ID tokens, use `Custom_parser`. Tests that use a made-up `id_token` need one with a matching `sub`.

::: danger An account with a shortened ID can open for another person
The stored ID can be the exact ID of a different user. For example, an account stored as `4711` for the user ` 4711` opens for the user `4711`. The warning in the log appears only when the user ` 4711` signs in, which can be later. Check the provider before you start `0.4.0`, and keep it off until its accounts are correct.
:::

**How to find an affected account:** the stored rows do not show that an ID was shortened. Look in the user list of the provider for IDs with outer whitespace. If there are none, and there were none before, you do not need to do anything. Otherwise, look for the shortened form of each one in `provider_user_id`.

If `0.4.0` has already run with the provider, this query also lists the new identities together with the earlier account. It is for PostgreSQL:

```sql
SELECT fresh.provider, fresh.id AS new_identity, fresh.user_id AS new_user,
       earlier.id AS earlier_identity, earlier.user_id AS earlier_user
FROM oauth_identities AS fresh
LEFT JOIN oauth_identities AS earlier
  ON earlier.provider = fresh.provider
 AND earlier.provider_user_id = trim(fresh.provider_user_id, E' \t\n\f\r')
WHERE fresh.provider_user_id <> trim(fresh.provider_user_id, E' \t\n\f\r');
```

For SQLite, replace `E' \t\n\f\r'` with `' ' || char(9, 10, 12, 13)`. If an application uses `camavel_socialite`, use its own table. An identity without an earlier account does not need a correction. A user whose sign-in was refused is not in the result.

**How to correct it:**

1. Stop all instances of the application, so that a sign-in that is still in progress, or an earlier release, cannot read or write a row. Make a backup.
2. For each affected row, check that the provider has, and had, only one user with this ID when you ignore outer whitespace. Otherwise, or if you cannot find out, the row does not show whose account it is. Disable these rows all at once, with [the script for provider names](#move-the-rows-to-another-name). Use a new name that is not in use, such as `disabled-acme`, and select only these rows for the table `affected`:

```sql
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities
  WHERE provider = 'acme' AND provider_user_id IN ('4711', '4712');
```

The users then [prove their identity](#enable-a-disabled-account-again). If you find more rows later, use another new name for them.

3. If the user of a remaining row has a new account, move the data that you want to keep to the earlier one.
4. Give the earlier identity the exact ID. Save this script as `correct-identity.sql`, and run it [with the same options](#move-the-rows-to-another-name). If there is not a new identity, leave out the `DELETE` from `oauth_identities`, and change `2` to `1`:

```sql
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities
  WHERE provider = 'acme'
    AND ((id = '<earlier identity>' AND provider_user_id = '4711')
      OR provider_user_id = ' 4711');

INSERT INTO upgrade_check SELECT 'the identities did not change',
  (SELECT count(*) FROM affected) = 2;

DELETE FROM oauth_identities
WHERE id = '<new identity>'
  AND provider = 'acme' AND provider_user_id = ' 4711';
UPDATE oauth_identities SET provider_user_id = ' 4711'
WHERE id = '<earlier identity>'
  AND provider = 'acme' AND provider_user_id = '4711';
INSERT INTO upgrade_check SELECT 'the earlier identity has the exact ID',
  EXISTS (SELECT 1 FROM oauth_identities
          WHERE id = '<earlier identity>'
            AND provider = 'acme' AND provider_user_id = ' 4711');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

5. [End the sessions](#end-the-sessions) that are not in the `sessions` table. This also applies to accounts whose owner you know, because another person could have used the shortened ID before.
6. Start only instances with `0.4.0`.

**If you go back to an earlier release:** keep the provider off. An earlier release shortens the ID again, so the user ` 4711` would not find the corrected row, and could open the account of the user `4711`.

## 2. Refreshing switch lockfiles while preserving six-way parity

The Camavel monorepo maintains six switch lockfiles:

- `camavel.opam.locked` (`{{ pins.defaultLockedCount }}` locked packages)
- `drivers/s3/camavel_driver_s3.opam.locked` (`{{ pins.s3LockedCount }}` locked packages)
- `drivers/smtp/camavel_driver_smtp.opam.locked` (`{{ pins.smtpLockedCount }}` locked packages)
- `drivers/redis/camavel_driver_redis.opam.locked` (`{{ pins.redisLockedCount }}` locked packages)
- `drivers/oauth/camavel_driver_oauth.opam.locked` (`{{ pins.oauthLockedCount }}` locked packages)
- `drivers/tls/camavel_driver_tls.opam.locked` (`{{ pins.tlsLockedCount }}` locked packages)

Every shared transitive package across all six lockfiles must resolve to the exact same version so enabling `dune-workspace.s3`, `dune-workspace.tls`, or `dune-workspace.drivers` does not downgrade or recompile core libraries.

### Refresh workflow

1. Update bounds in root `dune-project` and all five `drivers/*/dune-project` files, then promote all eighteen `.opam` files:

```bash
opam exec -- dune build --profile=ci @install --auto-promote
OCAMLPATH="$PWD/_build/install/default/lib" opam exec -- \
  dune build --profile=ci --workspace "$PWD/dune-workspace.drivers" --root drivers @install --auto-promote
```

2. Lock from a clean switch containing the exact intended versions. When locking root `camavel.opam.locked` from a developer switch that includes `utop`, keep `lwt`, `lwt_react`, `lambda-term`, `react`, `zed`, `melange`, `mlx`, `reason-react`, `reason-react-ppx`, `ocaml-lsp-server`, `ocamlformat`, and `utop` scoped to `& with-dev-setup` so production runtime closures stay free of Lwt and dev tools.
3. Verify lockfile bounds, six-way parity, and runtime, overlay, and dev/build SPDX license audits:

```bash
python3 scripts/check-opam-matrix.py --only sync,lint,bounds,lockfiles --json
python3 scripts/audit-licenses.py --mode minimum --lockfile camavel.opam.locked --json
python3 scripts/audit-licenses.py --mode s3-overlay --lockfile drivers/s3/camavel_driver_s3.opam.locked --json
python3 scripts/audit-licenses.py --mode smtp-overlay --lockfile drivers/smtp/camavel_driver_smtp.opam.locked --json
python3 scripts/audit-licenses.py --mode drivers-overlay --package camavel_driver_s3,camavel_driver_smtp,camavel_driver_redis,camavel_driver_oauth,camavel_driver_tls --dune-dir drivers --workspace dune-workspace.drivers --json
```

### Recovering from a shared-version mismatch

If `scripts/check-opam-matrix.py --only lockfiles` reports a `lockfile_parity_mismatch` between `camavel.opam.locked` and any driver lockfile:

1. Inspect the two reported versions (for example `cohttp-eio=6.3.0` vs `6.3.1`).
2. Align all six lockfiles inside the same opam switch (`opam switch export` / `opam lock`) rather than locking driver overlays from a different switch timestamp.
3. Re-run `python3 scripts/check-opam-matrix.py --only lockfiles,installability --json` until `sharedLockParityMismatches` is `0`.

## 3. Executing a lockstep OCaml and Melange minor compiler upgrade

Camavel does not bump `ocaml` opportunistically. Advance from OCaml `{{ pins.ocaml }}` + `melange {{ pins.melange }}` to a future minor series (for example OCaml `5.6.x` + `melange *-56`) only inside an isolated test `OPAMROOT` before touching repository bounds:

1. **Create an isolated probe switch** (do not mutate your active working switch during feasibility testing):

```bash
export PROBE_OPAMROOT="$(mktemp -d)/opam"
opam init --root="$PROBE_OPAMROOT" --bare --disable-sandboxing --yes
opam switch create --root="$PROBE_OPAMROOT" camavel-probe ocaml-base-compiler.5.6.0 --yes
eval "$(opam env --root="$PROBE_OPAMROOT" --switch=camavel-probe --set-switch)"
```

2. **Verify the six-package lockstep alignment gate:** Attempt a single co-installable solve for `melange` (target compiler suffix), `ppxlib`, `ocaml-lsp-server`, `ocamlformat`, `eio`, and `caqti-eio`. If any of the six packages is missing or caps the target compiler, stop and hold the current OCaml `5.5.x` pin.
3. **Update repository pins atomically** once all six solve cleanly on both macOS `arm64` and Linux `x86_64`:
   - Update `ocaml` and tool bounds in root `dune-project`, all five `drivers/*/dune-project` files, and `packages/camavel_cli/cmd_new.ml`.
   - Update `packages/camavel/version.ml` (`ocaml_target`), `packages/camavel_cli/cmd_doctor.ml`, `.ocamlformat`, `Dockerfile`, and `.github/workflows/ci.yml`.
   - Regenerate all eighteen `.opam` files and refresh all six `.opam.locked` files.
   - Run the complete verification suite (`dune build --profile=ci @all @melange @check @fmt`, `dune runtest`, driver overlays, `scripts/check-opam-matrix.py --json`, `scripts/audit-licenses.py`, and VitePress docs build + `verify:dist` + `verify:snippets`).

## 4. Verifying SQL migrations, `db:check`, TypeScript contracts, and Melange bundles

After upgrading Camavel or refreshing dependencies inside an application, run the full post-upgrade verification sequence:

```bash
# 1. Verify SQL migrations and live catalog parity
camavel migrate:status --json
camavel migrate --json
camavel migrate:check-drift --json
camavel db:check --json

# 2. Verify contract parity across OCaml, TypeScript, and Melange
camavel contract:generate --check --json

# 3. Vue 3 + TypeScript frontend verification
npm run typecheck
npm run build

# 4. Melange + reason-react frontend verification (for --melange apps)
dune build @melange
npm run build
```

`camavel db:check` needs a migrated PostgreSQL database. When `DATABASE_URL` in `.env` names a SQLite file, pass `--database-url postgresql://...`.

If `camavel contract:generate --check --json` exits `4`, regenerate the TypeScript declarations with `camavel contract:generate --json`, re-run `npm run typecheck`, and review the diff before committing.

## 5. Maintainer checklist for cutting an annotated release tag

`dune subst` invokes `git describe --always --dirty --abbrev=7`, which substitutes `%%VERSION_NUM%%` cleanly **only** on annotated Git tags. Lightweight tags (`git tag v0.1.0`) produce a 7-character commit hash instead of a SemVer string.

1. Align `(version X.Y.Z)` across root `dune-project`, all five `drivers/*/dune-project` files, and `fallback_version` in `packages/camavel/version.ml`.
2. Regenerate all eighteen `.opam` files (`dune build @install --auto-promote` across the default workspace and `dune-workspace.drivers`).
3. Update `CHANGELOG.md` with the release date and user-facing changes.
4. Refresh the public `.mli` baseline when public interfaces intentionally expand or change across a minor release:

```bash
python3 scripts/check-opam-matrix.py --write-baseline
```

5. Run all CI checks locally (`scripts/check-opam-matrix.py --selftest`, `scripts/check-opam-matrix.py --json`, `scripts/audit-licenses.py`, full `dune runtest` against SQLite and PostgreSQL `{{ pins.postgres }}`, driver overlays, and VitePress `build` + `verify:dist` + `verify:snippets`).
6. Create an **annotated** release tag:

```bash
git tag -a vX.Y.Z -m "Release vX.Y.Z"
```

7. Verify `git describe --exact-match --tags` prints `vX.Y.Z` before pushing the tag or opening an opam-repository pull request.

8. Generate the six release archives and eighteen opam entries from the verified annotated tag with `python3 scripts/verify-opam-release.py --from-tag --out-dir /tmp/camavel-opam-release --json`. This embeds the tagged commit in the core archive and validates the generated package entries against their archive checksums.
