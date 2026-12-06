<script setup lang="ts">
import { computed } from 'vue'
import { useRoute, withBase } from 'vitepress'
import { data as pins } from '../toolchain.data'

const route = useRoute()

const snapshotMatch = computed(() => route.path.match(/^(?:\/camavel)?\/(v\d+\.\d+)\/(.*)$/))
const snapshotVersion = computed(() => snapshotMatch.value?.[1] ?? null)
const latestHref = computed(() => {
  const rest = snapshotMatch.value?.[2] ?? ''
  return withBase(`/${rest}`)
})
</script>

<template>
  <aside class="fw-alpha-banner" role="note" aria-label="Pre-1.0 beta status">
    <div v-if="snapshotVersion" class="fw-alpha-banner-inner">
      <span class="fw-alpha-pill">{{ snapshotVersion }} Snapshot</span>
      <span class="fw-alpha-copy">
        Frozen {{ snapshotVersion }} manual (Pre-1.0 Beta · OCaml {{ pins.ocaml }} · Dune {{ pins.dune }}) ·
        <a :href="latestHref">Read latest docs</a> · An independent project inspired by Laravel.
      </span>
    </div>
    <div v-else class="fw-alpha-banner-inner">
      <span class="fw-alpha-pill">Pre-1.0 Beta</span>
      <span class="fw-alpha-copy">
        OCaml {{ pins.ocaml }} · Dune {{ pins.dune }} · Eio {{ pins.eio }} · Melange {{ pins.melange }} · Inertia {{ pins.inertia }} · MIT License · An independent project inspired by Laravel.
      </span>
    </div>
  </aside>
</template>
