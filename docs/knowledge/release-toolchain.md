---
type: "architecture"
title: "Production image and starter toolchain"
description: "Debian 13 release images, PostgreSQL major upgrades, the Vite starter toolchain, and opam-repository checks."
tags: [deployment, docker, postgres, frontend]
---

# Production image and starter toolchain

The repository release image and CLI Dockerfile templates pair a Debian 13 builder with a Debian 13 runtime. The official OCaml builder still invokes opam 2.1 by default. Check `/usr/bin/opam-2.6 --version` for `2.6.1`, select that executable in the builder, and reinitialize the image's opam root with `opam init --reinit --disable-sandboxing --no-setup -y`. This conversion belongs inside the isolated image build. Camavel uses OCaml 5.5.2 and installs the repository lock with `--locked`.

For a Trixie port of another framework such as Haskavel, pair builder and runtime libc versions, re-resolve the framework lock in the new builder, and use the target distro's native package names. Check dynamic linkage of every shipped binary inside the final runtime with `ldd`. Boot with fresh disposable volumes under the production user, run migrations and readiness checks, and exercise password authentication through the deployed proxy in a browser. Camavel verifies the web binary's Argon2 linkage explicitly.

The production Compose database remains PostgreSQL 16. CI tests PostgreSQL 16 and 19. The upgrade rehearsal seeds real Camavel tables, restores into a separate PostgreSQL 19 volume at `/var/lib/postgresql`, verifies migration drift and query compatibility, and demonstrates rejecting the old volume and a truncated archive. It also verifies that a schema conflict rolls back the restore and that the original 16 cluster restarts with its data intact.

New starter frontends use Vite 8 and Node.js 22.12.0 or later. Vue keeps stable TypeScript 6 for `vue-tsc` because Volar's published peer dependency requires TypeScript below 7. The Melange opam package requires OCaml below 5.6. React and Melange import the plugin's Fast Refresh preamble from their Vite entries so it can run under Camavel's default CSP. Generated app smoke tests cover Vite's asset manifest, auth forms, and live updates.

The full starter links Sanctum and Facture for all three frontends. Keep both dependencies in the generated Dune and opam manifests with the same bounds as Camavel. Minimal scaffolds remove those links and dependencies. Installing the CLI alone does not install either add-on.

opam-repository builds each package with its oldest allowed dependencies, and runs macOS tests in a sandbox that denies IP sockets. The `lower-bounds` job in `ci.yml` solves the core packages and the drivers separately, because the bounds of one set can hide a bound that is too low in the other. Each package can still get slightly newer versions than it would alone. The macOS job runs the HTTP, Inertia, and driver tests again under the same network rules. Tests that need loopback sockets use `Loopback_case.test_case`, which skips them only when binding fails with `EPERM`. When code starts to use a newer dependency API, raise the bound in `dune-project` in the same change.

The Debian image job signs in with Chromium through Caddy. Docker adds a network interface for each container, and its IPv6 address becomes usable one to two seconds later. Chromium then closes its HTTP/2 connections with `ERR_NETWORK_CHANGED`. `scripts/smoke-release-image.sh` therefore waits until the network addresses are stable before it starts the browser. The browser check does not retry, and it logs each failed request with its error code. When the check fails, it also prints the console errors of the page.

The release version is in the root and driver `dune-project` files, the six lock files, `packages/camavel/version.ml` and `version.mli`, and the `User-Agent` of `camavel_socialite`, which does not depend on `camavel`. `scripts/check-opam-matrix.py --only sync` compares `version.ml` and this `User-Agent` with `dune-project`. The `deploy` job of `docs.yml` waits until the version in `dune-project` has a public GitHub release, because the pages tell readers to install it. A draft does not count. Run the workflow on `main` after the release is published. A minor release also changes the application range in `packages/camavel_cli/cmd_new.ml`, its cram test, and the documentation, and freezes a new snapshot. CI compares only the snapshot of the current line with the live pages, so restore the earlier snapshot to the text of its last release tag when pages changed after that tag.
