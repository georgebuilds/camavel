<script setup lang="ts">
import { computed } from "vue";
import { Link, useForm, usePage } from "@inertiajs/vue3";
import type { ResetPasswordPageProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<ResetPasswordPageProps>();
const page = usePage();

const form = useForm({
  token: props.initial_token,
  password: "",
  password_confirmation: "",
});

const flashWarning = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.warning === "string" ? flash.warning : null;
});

const bagErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.authReset as Record<string, string> | undefined;
  return bag ?? {};
});

function submitReset() {
  form.post(props.action_url, {
    errorBag: "authReset",
    preserveScroll: true,
    onFinish: () => {
      form.reset("password", "password_confirmation");
    },
  });
}
</script>

<template>
  <div data-page-component="Auth/ResetPassword">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.loginShow()" class="cm-brand">Camavel</Link>
          <span class="cm-badge">Inertia v3 + Vue 3</span>
        </div>
        <nav class="cm-nav" aria-label="Authentication">
          <Link :href="props.login_url" class="cm-nav-link">Sign in</Link>
          <a :href="routes.htmlResetPasswordShow()" class="cm-nav-link">HTMX Companion</a>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <section class="cm-card cm-auth-card">
        <h1>Reset password</h1>

        <div v-if="flashWarning" role="alert" class="cm-alert-warn" data-testid="flash-warning">
          {{ flashWarning }}
        </div>

        <p v-if="props.initial_email" class="cm-post-meta" data-testid="reset-email-hint">
          Resetting password for {{ props.initial_email }}
        </p>

        <form @submit.prevent="submitReset" data-testid="reset-password-form" novalidate>
          <div class="cm-field">
            <label for="reset-token" class="cm-label">Reset token</label>
            <input
              id="reset-token"
              v-model="form.token"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(bagErrors.token || form.errors.token) }"
              data-testid="input-token"
            />
            <p
              v-if="bagErrors.token || form.errors.token"
              role="alert"
              class="cm-field-errors"
              data-testid="error-token"
            >
              {{ bagErrors.token || form.errors.token }}
            </p>
          </div>

          <div class="cm-field">
            <label for="reset-password" class="cm-label">New password</label>
            <input
              id="reset-password"
              v-model="form.password"
              type="password"
              autocomplete="new-password"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(bagErrors.password || form.errors.password) }"
              data-testid="input-password"
            />
            <p
              v-if="bagErrors.password || form.errors.password"
              role="alert"
              class="cm-field-errors"
              data-testid="error-password"
            >
              {{ bagErrors.password || form.errors.password }}
            </p>
          </div>

          <div class="cm-field">
            <label for="reset-password-confirmation" class="cm-label">Confirm new password</label>
            <input
              id="reset-password-confirmation"
              v-model="form.password_confirmation"
              type="password"
              autocomplete="new-password"
              class="cm-input"
              :class="{
                'is-invalid': Boolean(
                  bagErrors.password_confirmation || form.errors.password_confirmation
                ),
              }"
              data-testid="input-password-confirmation"
            />
            <p
              v-if="bagErrors.password_confirmation || form.errors.password_confirmation"
              role="alert"
              class="cm-field-errors"
              data-testid="error-password-confirmation"
            >
              {{ bagErrors.password_confirmation || form.errors.password_confirmation }}
            </p>
          </div>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="form.processing"
              data-testid="submit-reset"
            >
              Reset password
            </button>
            <Link :href="props.login_url" class="cm-btn cm-btn-secondary">Back to sign in</Link>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
