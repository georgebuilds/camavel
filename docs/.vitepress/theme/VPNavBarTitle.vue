<script setup lang="ts">
import { computed } from 'vue'
import { useData, withBase } from 'vitepress'
import { useSidebar, VPImage } from 'vitepress/theme'

const { site, theme } = useData()
const { hasSidebar } = useSidebar()

const link = computed(() =>
  typeof theme.value.logoLink === 'string'
    ? theme.value.logoLink
    : theme.value.logoLink?.link,
)

const rel = computed(() =>
  typeof theme.value.logoLink === 'string'
    ? undefined
    : theme.value.logoLink?.rel,
)

const target = computed(() =>
  typeof theme.value.logoLink === 'string'
    ? undefined
    : theme.value.logoLink?.target,
)
</script>

<template>
  <div class="VPNavBarTitle" :class="{ 'has-sidebar': hasSidebar }">
    <div class="fw-brand-group">
      <a
        class="gb-link"
        href="https://georgebuilds.com"
        aria-label="georgebuilds home"
      >
        <span class="gb-abbr" aria-hidden="true">gb</span><span class="gb-full">georgebuilds</span>
      </a>
      <span class="gb-sep" aria-hidden="true">/</span>
      <a
        class="title"
        :href="link ?? withBase('/')"
        :rel="rel"
        :target="target"
      >
        <slot name="nav-bar-title-before" />
        <img
          class="fw-nav-logo"
          :src="withBase('/logo.svg')"
          alt=""
          aria-hidden="true"
          width="23"
          height="26"
        />
        <VPImage v-if="theme.logo" class="logo" :image="theme.logo" />
        <span v-if="theme.siteTitle" v-html="theme.siteTitle"></span>
        <span v-else-if="theme.siteTitle === undefined">{{ site.title }}</span>
        <slot name="nav-bar-title-after" />
      </a>
    </div>
  </div>
</template>

<style scoped>
.fw-brand-group {
  display: flex;
  align-items: center;
  border-bottom: 1px solid transparent;
  width: 100%;
  height: var(--vp-nav-height);
}

.title {
  display: flex;
  align-items: center;
  flex-shrink: 0;
  height: 100%;
  font-size: 16px;
  font-weight: 600;
  color: var(--vp-c-text-1);
  transition: opacity 0.25s;
}

@media (min-width: 960px) {
  .VPNavBarTitle.has-sidebar .fw-brand-group {
    border-bottom-color: var(--vp-c-divider);
  }
}

.fw-nav-logo {
  display: block;
  flex-shrink: 0;
  height: 26px;
  width: auto;
  margin-right: 8px;
}

:deep(.logo) {
  margin-right: 8px;
  height: var(--vp-nav-logo-height);
}
</style>
