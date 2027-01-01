---
title: Upgrading and dependency pins
description: "Step-by-step checklists for upgrading Camavel apps from 0.1.x to 0.4.0, maintaining six-way .opam.locked parity, executing lockstep OCaml + Melange compiler upgrades, and cutting annotated release tags."
---

<script setup lang="ts">
import snapshotData from '../snapshot-data.json'
const pins = snapshotData.pins
</script>

# Upgrading and dependency pins

This guide covers routine application upgrades, six-way opam lockfile parity maintenance, lockstep OCaml + Melange minor compiler upgrades, post-upgrade database and contract verification, and cutting annotated release tags.

For the exact tested version matrix and support tiers, see [Compatibility and upgrade policy](/v0.4/reference/compatibility).

## 1. Upgrading a Camavel application

For `0.4.0`, follow [Upgrading a `0.3` application to `0.4.0`](#upgrading-a-0-3-application-to-0-4-0). These steps are the general procedure for every release:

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
   - For minor upgrades (`0.1.x` to `0.2.0`), update each `camavel*` dependency in `dune-project` to `(and (>= 0.2.0) (< 0.3.0))`; for `0.2.x` to `0.3.0`, use `(and (>= 0.3.0) (< 0.4.0))`; for `0.3.x` to `0.4.0`, use `(and (>= 0.4.0) (< 0.5.0))`. Promote the generated `<app>.opam`:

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

### Upgrading a `0.3` application to `0.4.0`

**Most applications only change the dependency range.** `0.4.0` does not have a new migration or a new required setting. In the generated files, only the version ranges in `dune-project` and `<app>.opam` changed, and the Caddy image in `compose.prod.yaml`. You can [update Caddy](#update-caddy-separately) at another time. Sessions and two-factor authentication secrets from `0.3` stay valid. Only the [account corrections](/v0.4/guide/correct-social-accounts), which most applications do not need, end sessions.

#### Short check

Search for a social sign-in package:

```bash
grep -rnE "camavel_(driver_oauth|socialite)" --include=dune --include=dune-project \
  --exclude-dir=_build --exclude-dir=node_modules --exclude-dir=_opam .
```

| Result | What you need |
| --- | --- |
| Nothing is found, and the application never used one of these packages | [Step 1](#step-1-change-the-range-and-build) only. Then deploy. |
| `camavel_socialite` | Step 1, and [Provider names](#provider-names) and [Subject identifiers](#subject-identifiers) in step 3 |
| `camavel_driver_oauth` | All steps |

If you use one of these packages, or used one before with the same database, also answer these two questions for every provider. Look at the whole history of the database, not only at the current configuration:

1. **Did another provider or issuer ever use this provider name?** Include providers that you removed, an issuer URL that you changed, names that are set in code, and other applications with the same database. If the answer is yes, or if you do not know, follow [Provider names](/v0.4/guide/correct-social-accounts#provider-names).
2. **Could a user ID from its `userinfo_endpoint` ever start or end with whitespace?** Google and GitHub do not send such IDs. For another provider, only its documentation, its operator, or a complete list of its users, including deleted ones, can show that the answer is no. An incomplete list does not. If the answer is yes, or if you do not know, follow [Subject identifiers](/v0.4/guide/correct-social-accounts#subject-identifiers).

Keep sign-in with a provider off until you have both answers. If both procedures apply, keep it off until both are finished. An account that two people could have opened needs more: [hold all access to it](/v0.4/guide/correct-social-accounts#hold-the-affected-accounts), including the password, other providers, and API tokens, until its owner is proven.

If your application still has the code of `0.3.0` or `0.3.1`, also make the changes for [`0.3.2`](#upgrading-a-0-3-0-or-0-3-1-application-to-0-3-2), which are required in production. You can install `0.4.0` directly and make both sets of changes together.

#### Step 1: Change the range and build

1. In `dune-project`, change the range of each `camavel*` package from `(>= 0.3.0) (< 0.4.0)` to `(>= 0.4.0) (< 0.5.0)`:

   ```bash
   sed -E -i.bak 's/\((camavel[a-z0-9_]*) \(and (:with-test )?\(>= 0\.3\.[0-9]+\) \(< 0\.4\.0\)\)/(\1 (and \2(>= 0.4.0) (< 0.5.0))/g' dune-project
   diff dune-project.bak dune-project
   grep -n camavel dune-project
   ```

   The command changes only ranges that are written like in a generated application, and it does not change other packages. Check in the last output that every `camavel*` package has the new range, and edit the others by hand. Then delete `dune-project.bak`.
2. Look for `0.4.0` in the list of versions:

   ```bash
   opam update
   opam show camavel -f all-versions
   ```

   A release can be on GitHub before it is in the opam repository. If `0.4.0` is not in the list, or if you installed an earlier release from Git, pin all Camavel packages to the release tag:

   ```bash
   opam pin add --recursive --no-action \
     "git+https://github.com/georgebuilds/camavel.git#v0.4.0"
   ```

   The generated production `Dockerfile` also installs from opam, and its base image has its own copy of the opam repository, which can be older. Use the online repository there, and the same pins:

   ```dockerfile
   RUN opam repository set-url default https://opam.ocaml.org \
       && opam pin add --recursive --no-action -y \
          "git+https://github.com/georgebuilds/camavel.git#v0.4.0" \
       && opam install . camavel_cli --deps-only -y \
       && opam install camavel_cli -y
   ```

   When `0.4.0` is in the list later, remove the `opam pin` line from the `Dockerfile`. On your computer, you can remove the pins with `opam pin remove $(opam pin list --short | grep '^camavel')`.
3. Install the packages. Name every Camavel package that your application uses. This list is for a generated application:

   ```bash
   opam upgrade camavel camavel_cli camavel_test camavel_sanctum camavel_facture
   ```

4. Update `<app>.opam`, build, and run the tests. The first command exits with status `1` when it changes the file. The second one installs what the tests need, such as Melange for a Vue application:

   ```bash
   dune build @install --auto-promote
   opam install . --deps-only --with-test
   dune build
   dune runtest
   ```

   If the tests fail with `Library "melange" not found` although it is installed, Dune repeats the result of an earlier run. Run `dune clean`, and then `DUNE_CACHE=disabled dune runtest` once.
5. If you keep a lock file, write it again with `opam lock . --lock-dir=.`. Commit it together with `dune-project` and `<app>.opam`.

Two-factor authentication does not need a change. `Totp.Enrolment` is a new and optional way to store the algorithm with the secret. Before you start to use it, read [Record the algorithm of each enrolment](/v0.4/guide/authentication-and-sessions#record-the-algorithm-of-each-enrolment), because it limits which release you can go back to.

**If you do not use a social sign-in package, you are finished.** Deploy as usual. Then consider [updating Caddy](#update-caddy-separately).

#### Step 2: Correct compile errors (`camavel_driver_oauth`)

Ordinary calls compile as before. You need a change only in these cases:

- **A `match` on `Jwk_verify.verify_error`** needs the case `| Untrusted_audience -> ...`.
- **A `match` on `Jwk_verify.alg` or on the key type of `Jwk_verify.jwk`** needs the new cases `ES384`, `PS256`, `ML_DSA_44`, `ML_DSA_65`, and `ML_DSA_87`, or `` `P384 `` and `` `Akp ``.
- **Code that builds a `Provider.config` record** needs the fields `id_token_policy` and `trusted_audiences`. See [Update a configuration record](/v0.4/guide/oauth-social-login#update-a-configuration-record-for-0-4-0).
- **Code that stores `Oauth_client.create`, `Jwk_verify.verify_id_token`, `Provider.google`, or `Provider.oidc_discover`** under its old type needs a wrapper. See [Update stored OAuth functions](/v0.4/guide/oauth-social-login#update-stored-oauth-functions-for-0-4-0).

#### Step 3: Check each provider before you deploy

Sign-in with Google and GitHub through the built-in configurations usually does not need a change, if your application has always used the names `google` and `github` only for them. Check the following points for every other provider.

##### Provider names

**Who is affected:** applications with either package that use

- the name `google` or `github` for another provider, for example `github` for GitHub Enterprise;
- one name for two providers;
- a name that another provider or issuer used at any earlier time, also if the configuration is correct today. Camavel cannot detect this, and it does not show an error;
- one name for one provider with two different token endpoint URLs. Examples are a second client with an alternate host, and a configuration reload in a running process that changes the URL. This applies to `camavel_socialite`, and to `camavel_driver_oauth` for configurations that do not use ID tokens, such as GitHub. Camavel compares the URLs, so it treats these as two providers.

**What you see:** the provider constructor returns an error, or `create` raises `Invalid_argument` with both providers in the message. If your application creates its clients at startup, it does not start. See [Give each provider its own name](/v0.4/guide/oauth-social-login#give-each-provider-its-own-name) for the cases that Camavel cannot detect.

**What to do:**

- **Google or GitHub itself under another configuration:** use `Provider.google` or `Provider.github`. The name stays the same.
- **One provider with two token endpoint URLs:** use the same URL for every client with this name. If the URL must change, restart the process instead of reloading the configuration. If this was always the same provider, the stored accounts are correct, and you do not need to change them.
- **Every other case, also an earlier use of the name:** give each provider its own name. Then [correct the stored accounts](/v0.4/guide/correct-social-accounts#provider-names) before you start `0.4.0`.

##### Subject identifiers

**Who is affected:**

- Users whose ID from a `userinfo_endpoint` starts or ends with a space or a line break. Google and GitHub do not send such IDs. With `camavel_driver_oauth`, this is only possible for a configuration with `require_oidc_id_token = false`.
- Applications that use `camavel_socialite` with a `Standard_oidc` provider, including Google, that sends an ID token. Its `sub` must now be exactly the same string as the `sub` of the UserInfo response.

**What you see:**

- Earlier releases stored the ID without the outer whitespace, and now the exact value is used. An affected user gets a new, empty account, or an error that asks them to sign in first because the email address exists. The log has a warning for each such sign-in. It names the provider and does not contain the ID.
- Sign-in fails with `Userinfo_failed` if the two `sub` values are different or not strings, if one is repeated, or if Camavel cannot read a single string `sub` from the ID token.
- Sign-in fails with `Token_exchange_failed` if `id_token` is empty, `null`, or not a string.

**What to do:**

- Answer question 2 of the [short check](#short-check). If IDs with outer whitespace exist or existed, or if you cannot find out, an account can open for another person. Keep this provider off, and [correct the accounts](/v0.4/guide/correct-social-accounts#subject-identifiers) before you start `0.4.0`.
- If your provider sends an empty or `null` `id_token` because it does not support ID tokens, use `Custom_parser`.
- Tests that use a made-up `id_token` need one with a matching `sub`.

##### ID tokens with several audiences

**Who is affected:** applications that use `camavel_driver_oauth` with a provider whose ID tokens name other audiences next to your client ID. Most providers do not do this. `camavel_socialite` is not affected.

**What you see:** sign-in fails with `Id_token_verification_failed Untrusted_audience`. The message says that the token names an untrusted audience. Earlier releases accepted such a token when its `azp` claim was your client ID.

**What to do:** before you upgrade, decode the payload of an ID token from each provider and look at `aud`. If it lists other values, and you trust them, add them to `~trusted_audiences` or `OAUTH_GOOGLE_TRUSTED_AUDIENCES`. See [Trust another audience](/v0.4/guide/oauth-social-login#trust-another-audience). If you do not know a value, ask your provider why it is there before you list it.

##### Short RSA keys and unusual keys or tokens

**Who is affected:** applications that use `camavel_driver_oauth` with a provider that signs with an RSA key shorter than 2048 bits, or that sends one of the unusual values in [Tokens and keys that are refused](/v0.4/guide/oauth-social-login#tokens-and-keys-that-are-refused), such as a `crit` header.

**What you see:** sign-in fails, and the error names the reason, for example `RSA key shorter than 2048 bits`.

**What to do:** look at the keys in the `jwks_uri` of your provider. In an RSA key of 2048 bits, `n` has 342 characters. If a key is shorter, see [Providers with short RSA keys](/v0.4/guide/oauth-social-login#providers-with-short-rsa-keys).

##### Keys with the same key ID

**Who is affected:** applications that use `camavel_driver_oauth` with a provider that publishes more than four usable keys of one type with the same `kid`. We do not know of such a provider.

**What you see:** sign-in fails with `Id_token_verification_failed Invalid_signature` when one of the later keys signed the token.

**What to do:** look at the key set of your provider. If it has such keys, ask the provider to give each key its own `kid`. See [Keys with the same key ID](/v0.4/guide/oauth-social-login#keys-with-the-same-key-id).

#### Step 4: Deploy and sign in once

Deploy, and then sign in once with each provider, with an account that existed before the upgrade. It must open the same account. If you corrected stored accounts, start only instances with `0.4.0`. Otherwise, instances with `0.3` and `0.4.0` can run at the same time during the deployment.

If you go back to `0.3`, keep the separate provider names, and keep a provider off if you corrected its accounts. Earlier releases do not refuse a shared name, and they shorten user IDs again. See what each procedure says about going back: [provider names](/v0.4/guide/correct-social-accounts#move-the-rows-to-another-name) and [subject identifiers](/v0.4/guide/correct-social-accounts#if-you-go-back-to-an-earlier-release).

#### Update Caddy separately

Do this if you deploy with the generated `compose.prod.yaml`. Updating the Camavel packages does not change that file, so your application stays on `caddy:2.9-alpine` until you edit it. `0.4.0` works with both versions. Caddy 2.11 has later security fixes, and it supports [post-quantum key exchange](/v0.4/guide/post-quantum-tls) with browsers.

Before you change the image, check two things:

- **Large request headers:** By default, Caddy 2.11 is configured for at most 16 KiB of headers in a request. Larger requests, for example with many or very large cookies, can fail with status `431` or a closed connection.
- **Header names with `_` or `.`:** Caddy 2.11 removes these request headers before they reach your application. Search your code and your API clients for such names.

Then follow [Update Caddy in an existing application](/v0.4/cookbook/production-caddy-docker#_6-update-caddy-in-an-existing-application), which has the commands and the settings that change both limits. Do it in a separate deployment, so that you can tell which change caused a problem.

### Upgrading a `0.3.0` or `0.3.1` application to `0.3.2`

For `0.3.2`, the dependency range `(and (>= 0.3.0) (< 0.4.0))` stays the same, and the public API is compatible. Applications own their generated code, so some fixes need the manual changes below.

Start with the packages. Update the list to match the Camavel packages that your application uses:

```bash
opam update
opam upgrade camavel camavel_cli camavel_test camavel_sanctum camavel_facture
```

**Required before you deploy to production**

1. **Install a mail transport.** The web server, queue worker, and scheduler now refuse to start in production without one, because mail was previously written to disk and recorded as sent. Follow [Send mail in production](/v0.4/guide/mail-and-capture#send-mail-in-production), including [Applications generated before `0.3.2`](/v0.4/guide/mail-and-capture#applications-generated-before-0-3-2), which lists the changes to `bin/main.ml` and `compose.prod.yaml`. To keep capturing mail in staging, set `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true`.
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
7. **Connect password resets to Redis sessions.** Applications that keep sessions in Redis must pass `Redis_session_store.on_password_reset` to `Camavel.Auth.create`. See [Redis and Valkey](/v0.4/guide/redis-and-valkey).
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

1. Align `(version X.Y.Z)` across root `dune-project`, all five `drivers/*/dune-project` files, `fallback_version` in `packages/camavel/version.ml`, and `default_user_agent` in `packages/camavel_socialite/camavel_socialite.ml`. For a minor release, also change the application range in `packages/camavel_cli/cmd_new.ml`, and freeze the documentation with `npm --prefix docs run snapshot -- --version vX.Y`.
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
9. Create the GitHub release as a draft, compare its assets with the archives, and then publish it. The documentation site is not deployed from `main` while the version in `dune-project` does not have a public release, so run the workflow "Docs and GitHub Pages" on `main` after you publish. It deploys only the current commit of `main`. To go back to an earlier site, run it on `main` with the full SHA of an earlier commit in `rollback_commit`. The next push to `main` deploys the current site again.
