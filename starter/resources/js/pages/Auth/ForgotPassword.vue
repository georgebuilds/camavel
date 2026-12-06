<script setup lang="ts">
import { computed } from "vue";
import { Link, useForm, usePage } from "@inertiajs/vue3";
import type { ForgotPasswordPageProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<ForgotPasswordPageProps>();
const page = usePage();

const form = useForm({
  email: "",
});

const flashSuccess = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.success === "string" ? flash.success : null;
});

const flashWarning = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.warning === "string" ? flash.warning : null;
});

const bagErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.authForgot as Record<string, string> | undefined;
  return bag ?? {};
});

function submitForgot() {
  form.post(props.action_url, {
    errorBag: "authForgot",
    preserveScroll: true,
  });
}
</script>

<template>
  <div data-page-component="Auth/ForgotPassword">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.loginShow()" class="cm-brand">Camavel</Link>
          <span class="cm-badge">Inertia v3 + Vue 3</span>
        </div>
        <nav class="cm-nav" aria-label="Authentication">
          <Link :href="props.login_url" class="cm-nav-link">Sign in</Link>
          <a :href="routes.htmlForgotPasswordShow()" class="cm-nav-link">HTMX Companion</a>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <section class="cm-card cm-auth-card">
        <h1>Forgot password</h1>

        <div v-if="flashSuccess" role="status" class="cm-flash cm-flash-success" data-testid="flash-success">
          {{ flashSuccess }}
        </div>

        <div v-if="flashWarning" role="alert" class="cm-alert-warn" data-testid="flash-warning">
          {{ flashWarning }}
        </div>

        <form @submit.prevent="submitForgot" data-testid="forgot-password-form" novalidate>
          <div class="cm-field">
            <label for="forgot-email" class="cm-label">Email</label>
            <input
              id="forgot-email"
              v-model="form.email"
              type="email"
              autocomplete="username"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(bagErrors.email || form.errors.email) }"
              placeholder="ada@example.com"
              data-testid="input-email"
            />
            <p
              v-if="bagErrors.email || form.errors.email"
              role="alert"
              class="cm-field-errors"
              data-testid="error-email"
            >
              {{ bagErrors.email || form.errors.email }}
            </p>
          </div>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="form.processing"
              data-testid="submit-forgot"
            >
              Send reset link
            </button>
            <Link :href="props.login_url" class="cm-btn cm-btn-secondary">Back to sign in</Link>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
