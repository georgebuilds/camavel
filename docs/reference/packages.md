---
title: Package map
description: "Live workspace inventory of Camavel's ten default MIT packages (including camavel_inertia_melange) and isolated S3 and SMTP/HTTP mail overlays, generated directly from dune-project and .mli interfaces."
---

<script setup lang="ts">
import { data as workspace } from '../.vitepress/workspace.data'
</script>

# Package map

This page is generated at build time from root `dune-project`, `drivers/s3/dune-project`, `drivers/smtp/dune-project`, `camavel.opam.locked`, and public `.mli` interfaces under `packages/`, `drivers/s3/`, and `drivers/smtp/`.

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
      <td><code>{{ pkg.name }}</code></td>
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
  <h3><code>{{ pkg.name }}</code></h3>
  <p>{{ pkg.synopsis }}</p>
  <ul class="fw-module-list">
    <li v-for="mod in pkg.modules" :key="mod"><code>{{ mod }}</code></li>
  </ul>
</div>
