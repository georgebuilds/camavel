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

5. **Run `camavel doctor`:** Verify that local OCaml (`5.5.x`), Dune (`3.25.x`), `ocamlformat` (`{{ pins.ocamlformat }}`), SQLite (`>= {{ pins.sqliteEngineMin }}`), PostgreSQL (`>= {{ pins.postgres }}.0`), and Node (`>= {{ pins.node }}.0.0`) meet the release floors:

```bash
camavel doctor --json
```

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
