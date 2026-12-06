<script setup lang="ts">
import { computed } from "vue";
import { Link, useForm, usePage } from "@inertiajs/vue3";
import type { LoginPageProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<LoginPageProps>();
const page = usePage();

const form = useForm({
  email: "",
  password: "",
  remember_me: false,
  intended: props.intended_path ?? "",
});

const flashSuccess = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.success === "string" ? flash.success : null;
});

const bagErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.authLogin as Record<string, string> | undefined;
  return bag ?? {};
});

function submitLogin() {
  form.post(props.action_url, {
    errorBag: "authLogin",
    preserveScroll: true,
    onFinish: () => {
      form.reset("password");
    },
  });
}
</script>

<template>
  <div data-page-component="Auth/Login">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.loginShow()" class="cm-brand">Camavel</Link>
          <span class="cm-badge">Inertia v3 + Vue 3</span>
        </div>
        <nav class="cm-nav" aria-label="Authentication">
          <Link :href="routes.loginShow()" class="cm-nav-link is-active">Sign in</Link>
          <Link :href="props.register_url" class="cm-nav-link">Create account</Link>
          <a :href="routes.htmlLoginShow()" class="cm-nav-link">HTMX Companion</a>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <section class="cm-card cm-auth-card">
        <h1>Sign in</h1>

        <div v-if="flashSuccess" role="status" class="cm-flash cm-flash-success" data-testid="flash-success">
          {{ flashSuccess }}
        </div>

        <div
          v-if="props.retry_after_seconds !== null"
          role="alert"
          class="cm-alert-warn"
          data-testid="retry-after-banner"
        >
          Too many sign-in attempts. Please wait {{ props.retry_after_seconds }} seconds before trying again.
        </div>

        <p v-if="props.intended_path" class="cm-post-meta" data-testid="intended-path-note">
          Sign in to continue to {{ props.intended_path }}.
        </p>

        <form @submit.prevent="submitLogin" data-testid="login-form" novalidate>
          <div class="cm-field">
            <label for="login-email" class="cm-label">Email</label>
            <input
              id="login-email"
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

          <div class="cm-field">
            <div class="cm-label-row">
              <label for="login-password" class="cm-label">Password</label>
              <Link :href="props.forgot_password_url" class="cm-nav-link" data-testid="forgot-password-link">
                Forgot password?
              </Link>
            </div>
            <input
              id="login-password"
              v-model="form.password"
              type="password"
              autocomplete="current-password"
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

          <label class="cm-check-row">
            <input v-model="form.remember_me" type="checkbox" data-testid="input-remember-me" />
            <span>Keep me signed in for 30 days</span>
          </label>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="form.processing"
              data-testid="submit-login"
            >
              Sign in
            </button>
            <Link :href="props.register_url" class="cm-btn cm-btn-secondary">Create account</Link>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
