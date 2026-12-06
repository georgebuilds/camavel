<script setup lang="ts">
import { computed } from "vue";
import { Link, useForm, usePage } from "@inertiajs/vue3";
import type { RegisterPageProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<RegisterPageProps>();
const page = usePage();

const form = useForm({
  email: "",
  password: "",
  password_confirmation: "",
});

const flashWarning = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.warning === "string" ? flash.warning : null;
});

const bagErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.authRegister as Record<string, string> | undefined;
  return bag ?? {};
});

function submitRegister() {
  form.post(props.action_url, {
    errorBag: "authRegister",
    preserveScroll: true,
    onFinish: () => {
      form.reset("password", "password_confirmation");
    },
  });
}
</script>

<template>
  <div data-page-component="Auth/Register">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.loginShow()" class="cm-brand">Camavel</Link>
          <span class="cm-badge">Inertia v3 + Vue 3</span>
        </div>
        <nav class="cm-nav" aria-label="Authentication">
          <Link :href="props.login_url" class="cm-nav-link">Sign in</Link>
          <Link :href="routes.registerShow()" class="cm-nav-link is-active">Create account</Link>
          <a :href="routes.htmlRegisterShow()" class="cm-nav-link">HTMX Companion</a>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <section class="cm-card cm-auth-card">
        <h1>Create account</h1>

        <div v-if="flashWarning" role="alert" class="cm-alert-warn" data-testid="flash-warning">
          {{ flashWarning }}
        </div>

        <p class="cm-post-meta">
          Passwords must be at least {{ props.min_password_bytes }} bytes long.
        </p>

        <form @submit.prevent="submitRegister" data-testid="register-form" novalidate>
          <div class="cm-field">
            <label for="register-email" class="cm-label">Email</label>
            <input
              id="register-email"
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
            <label for="register-password" class="cm-label">Password</label>
            <input
              id="register-password"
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
            <label for="register-password-confirmation" class="cm-label">Confirm password</label>
            <input
              id="register-password-confirmation"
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
              data-testid="submit-register"
            >
              Create account
            </button>
            <Link :href="props.login_url" class="cm-btn cm-btn-secondary">Back to sign in</Link>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
