import type { FormEvent } from "react";
import { Head, Link, useForm } from "@inertiajs/react";
import type { RegisterPageProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useErrorBag, useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function AuthRegister(props: RegisterPageProps) {
  const form = useForm({
    email: "",
    password: "",
    password_confirmation: "",
  });

  const flashWarning = useFlashString("warning");
  const bagErrors = useErrorBag("authRegister");
  const emailError = bagErrors.email || form.errors.email;
  const passwordError = bagErrors.password || form.errors.password;
  const confirmError =
    bagErrors.password_confirmation || form.errors.password_confirmation;

  function submitRegister(ev: FormEvent) {
    ev.preventDefault();
    form.post(props.action_url, {
      errorBag: "authRegister",
      preserveScroll: true,
      onFinish: () => {
        form.reset("password", "password_confirmation");
      },
    });
  }

  return (
    <div data-page-component="Auth/Register">
      <Head title="Create account" />
      <LayoutShell
        badge="Inertia v3 + React"
        brandText="Camavel"
        brandHref={routes.loginShow()}
        navLinks={
          <nav className="cm-nav" aria-label="Authentication">
            <Link href={props.login_url} className="cm-nav-link">
              Sign in
            </Link>
            <Link href={routes.registerShow()} className="cm-nav-link is-active">
              Create account
            </Link>
            <a href={routes.htmlRegisterShow()} className="cm-nav-link">
              HTMX Companion
            </a>
          </nav>
        }
      >
        <section className="cm-card cm-auth-card">
          <h1>Create account</h1>

          {flashWarning && (
            <div role="alert" className="cm-alert-warn" data-testid="flash-warning">
              {flashWarning}
            </div>
          )}

          <p className="cm-post-meta">
            Passwords must be at least {props.min_password_bytes} bytes long.
          </p>

          <form onSubmit={submitRegister} data-testid="register-form" noValidate>
            <div className="cm-field">
              <label htmlFor="register-email" className="cm-label">
                Email
              </label>
              <input
                id="register-email"
                type="email"
                autoComplete="username"
                value={form.data.email}
                onChange={(ev) => form.setData("email", ev.target.value)}
                className={"cm-input" + (emailError ? " is-invalid" : "")}
                placeholder="ada@example.com"
                data-testid="input-email"
              />
              {emailError && (
                <p role="alert" className="cm-field-errors" data-testid="error-email">
                  {emailError}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="register-password" className="cm-label">
                Password
              </label>
              <input
                id="register-password"
                type="password"
                autoComplete="new-password"
                value={form.data.password}
                onChange={(ev) => form.setData("password", ev.target.value)}
                className={"cm-input" + (passwordError ? " is-invalid" : "")}
                data-testid="input-password"
              />
              {passwordError && (
                <p role="alert" className="cm-field-errors" data-testid="error-password">
                  {passwordError}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="register-password-confirmation" className="cm-label">
                Confirm password
              </label>
              <input
                id="register-password-confirmation"
                type="password"
                autoComplete="new-password"
                value={form.data.password_confirmation}
                onChange={(ev) => form.setData("password_confirmation", ev.target.value)}
                className={"cm-input" + (confirmError ? " is-invalid" : "")}
                data-testid="input-password-confirmation"
              />
              {confirmError && (
                <p
                  role="alert"
                  className="cm-field-errors"
                  data-testid="error-password-confirmation"
                >
                  {confirmError}
                </p>
              )}
            </div>

            <div className="cm-actions">
              <button
                type="submit"
                className="cm-btn cm-btn-primary"
                disabled={form.processing}
                data-testid="submit-register"
              >
                Create account
              </button>
              <Link href={props.login_url} className="cm-btn cm-btn-secondary">
                Back to sign in
              </Link>
            </div>
          </form>
        </section>
      </LayoutShell>
    </div>
  );
}
