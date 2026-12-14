---
title: Package map
description: "Live workspace inventory of Camavel's thirteen official MIT packages (nine core plus the camavel_socialite, camavel_sanctum, camavel_facture, and camavel_inertia_melange add-ons) and five isolated production driver overlays (S3, SMTP, Redis, OAuth, and TLS), generated directly from dune-project and .mli interfaces."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
import snapshotData from '../snapshot-data.json'
const workspace = snapshotData.workspace
</script>

# Package map

This page is generated at build time from root `dune-project`, `drivers/s3/dune-project`, `drivers/smtp/dune-project`, `drivers/redis/dune-project`, `drivers/oauth/dune-project`, `drivers/tls/dune-project`, `camavel.opam.locked`, and public `.mli` interfaces under `packages/` and `drivers/`. The Camavel ecosystem has nine core packages and four official add-ons in the root workspace, plus five production drivers in isolated overlays: eighteen MIT packages in the Camavel release train. Companion libraries are not part of this workspace; see [Camavel ecosystem](/v0.2/concepts/ecosystem) for the tier model and naming rules. Browse the full hyperlinked signatures in the <a :href="withBase('/api/index.html')" target="_self">Unified OCaml and Melange API Reference</a>.

## Workspace packages

<table>
  <thead>
    <tr>
      <th>Package</th>
      <th>Path</th>
      <th>Version</th>
      <th>License</th>
      <th>Workspace</th>
      <th>Components</th>
    </tr>
  </thead>
  <tbody>
    <tr v-for="pkg in workspace.packages" :key="pkg.name">
      <td><a :href="withBase(pkg.apiHref)" target="_self"><code>{{ pkg.name }}</code></a></td>
      <td><code>{{ pkg.path }}</code></td>
      <td><code>{{ pkg.version }}</code></td>
      <td>{{ pkg.license }}</td>
      <td>{{ pkg.workspaceLabel }}</td>
      <td>
        <span v-if="pkg.modules.length > 0">library ({{ pkg.modules.length }} .mli)</span>
        <span v-for="exe in pkg.executables" :key="exe">, <code>exe:{{ exe }}</code></span>
      </td>
    </tr>
  </tbody>
</table>

The default workspace targets Dune language `{{ workspace.duneLang }}` under the `{{ workspace.license }}` license (`v{{ workspace.version }}`), and `camavel.opam.locked` pins **{{ workspace.lockedPackageCount }}** exact opam packages.

## Public `.mli` interfaces by package

<div v-for="pkg in workspace.packages" :key="pkg.name">
  <h3><a :href="withBase(pkg.apiHref)" target="_self"><code>{{ pkg.name }}</code></a></h3>
  <p>{{ pkg.synopsis }}</p>
  <ul class="fw-module-list">
    <li v-for="mod in pkg.moduleLinks" :key="mod.name"><a :href="withBase(mod.apiHref)" target="_self"><code>{{ mod.name }}</code></a></li>
  </ul>
</div>

## Opam release dry-run and public packaging verification

Before tagging a release or opening an `ocaml/opam-repository` pull request, dry-run all eighteen MIT packages (thirteen official packages plus five production drivers) across the six standalone release archives (`camavel-<ver>.tar.gz`, `camavel_driver_s3-<ver>.tar.gz`, `camavel_driver_smtp-<ver>.tar.gz`, `camavel_driver_redis-<ver>.tar.gz`, `camavel_driver_oauth-<ver>.tar.gz`, and `camavel_driver_tls-<ver>.tar.gz`):

```bash
python3 scripts/verify-opam-release.py --selftest --json
python3 scripts/verify-opam-release.py --version 0.2.0 --out-dir /tmp/camavel-opam-dryrun --lint-warnings=+all --json
```

The verifier exports tracked sources into an isolated staging directory without modifying your Git working tree, runs annotated-tag `dune subst` watermark substitution, packs deterministic `.tar.gz` tarballs with SHA-256 and SHA-512 checksums, generates canonical `opam-repository/packages/<pkg>/<pkg>.<ver>/opam` manifests, executes strict `opam lint` with local `file://` archive checksum checks, and verifies all eighteen packages sequentially in topological order from unpacked archives outside Git across `@install`, `@runtest` (with `DATABASE_URL` unset and without Node.js), and `ODOC_WARN_ERROR=true @doc`. Pass `--check-upstream` to query `opam.ocaml.org` for package name collisions.

For Inertia v3 wire protocol fixtures across `camavel_inertia` and `camavel_inertia_melange`, see [Inertia v3 compatibility](/v0.2/reference/inertia-compatibility).
