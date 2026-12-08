<script setup lang="ts">
import { computed } from "vue";
import { Link, usePage } from "@inertiajs/vue3";
import type { HomePageProps } from "../generated/types";
import { routes } from "../generated/routes";

interface LocalizedPageProps {
  locale?: string;
  translations?: Record<string, string>;
}

const props = defineProps<HomePageProps>();
const page = usePage();

const shared = computed(() => page.props as unknown as LocalizedPageProps);
const translations = computed(() => shared.value.translations ?? {});
const message = (key: string, fallback: string) =>
  translations.value[key] ?? fallback;
</script>

<template>
  <div data-page-component="Home" :data-locale="shared.locale ?? 'en_US'">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.home()" class="cm-brand">{{ props.app_name }}</Link>
          <span class="cm-badge">Camavel</span>
        </div>
        <nav class="cm-nav" aria-label="Account">
          <Link :href="props.login_url" class="cm-nav-link">
            {{ message("auth.sign_in", "Sign in") }}
          </Link>
          <Link :href="props.register_url" class="cm-nav-link">
            {{ message("auth.register", "Create account") }}
          </Link>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <section class="cm-card" data-testid="minimal-home">
        <p class="cm-principal">{{ shared.locale ?? "en_US" }}</p>
        <h1>{{ message("home.title", "A clean Camavel application") }}</h1>
        <p>
          {{
            message(
              "home.body",
              "Start building with authentication, jobs, mail, cache, and typed routes already wired.",
            )
          }}
        </p>
        <div class="cm-actions">
          <Link :href="props.register_url" class="cm-btn cm-btn-primary">
            {{ message("auth.register", "Create account") }}
          </Link>
          <Link :href="props.login_url" class="cm-btn cm-btn-secondary">
            {{ message("auth.sign_in", "Sign in") }}
          </Link>
        </div>
      </section>
    </main>
  </div>
</template>
