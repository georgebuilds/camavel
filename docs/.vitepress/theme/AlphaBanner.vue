<script setup lang="ts">
import { data as pins } from '../toolchain.data'
</script>

<template>
  <aside class="fw-alpha-banner" role="note" aria-label="Pre-1.0 alpha status">
    <div class="fw-alpha-banner-inner">
      <span class="fw-alpha-pill">Pre-1.0 Alpha</span>
      <span class="fw-alpha-copy">
        OCaml {{ pins.ocaml }} · Dune {{ pins.dune }} · Eio {{ pins.eio }} · Inertia {{ pins.inertia }} · MIT License · An independent project inspired by Laravel.
      </span>
    </div>
  </aside>
</template>
