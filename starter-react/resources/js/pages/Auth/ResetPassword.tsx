import type { FormEvent } from "react";
import { Head, Link, useForm } from "@inertiajs/react";
import type { ResetPasswordPageProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useErrorBag, useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function AuthResetPassword(props: ResetPasswordPageProps) {
  const form = useForm({
    token: props.initial_token,
    password: "",
    password_confirmation: "",
  });

  const flashWarning = useFlashString("warning");
  const bagErrors = useErrorBag("authReset");
  const tokenError = bagErrors.token || form.errors.token;
  const passwordError = bagErrors.password || form.errors.password;
  const confirmError =
    bagErrors.password_confirmation || form.errors.password_confirmation;

  function submitReset(ev: FormEvent) {
    ev.preventDefault();
    form.post(props.action_url, {
      errorBag: "authReset",
      preserveScroll: true,
      onFinish: () => {
        form.reset("password", "password_confirmation");
      },
    });
  }

  return (
    <div data-page-component="Auth/ResetPassword">
      <Head title="Reset password" />
      <LayoutShell
        badge="Inertia v3 + React"
        brandText="Camavel"
        brandHref={routes.loginShow()}
        navLinks={
          <nav className="cm-nav" aria-label="Authentication">
            <Link href={props.login_url} className="cm-nav-link">
              Sign in
            </Link>
            <a href={routes.htmlResetPasswordShow()} className="cm-nav-link">
              HTMX Companion
            </a>
          </nav>
        }
      >
        <section className="cm-card cm-auth-card">
          <h1>Reset password</h1>

          {flashWarning && (
            <div role="alert" className="cm-alert-warn" data-testid="flash-warning">
              {flashWarning}
            </div>
          )}

          {props.initial_email && (
            <p className="cm-post-meta" data-testid="reset-email-hint">
              Resetting password for {props.initial_email}
            </p>
          )}

          <form onSubmit={submitReset} data-testid="reset-password-form" noValidate>
            <div className="cm-field">
              <label htmlFor="reset-token" className="cm-label">
                Reset token
              </label>
              <input
                id="reset-token"
                type="text"
                value={form.data.token}
                onChange={(ev) => form.setData("token", ev.target.value)}
                className={"cm-input" + (tokenError ? " is-invalid" : "")}
                data-testid="input-token"
              />
              {tokenError && (
                <p role="alert" className="cm-field-errors" data-testid="error-token">
                  {tokenError}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="reset-password" className="cm-label">
                New password
              </label>
              <input
                id="reset-password"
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
              <label htmlFor="reset-password-confirmation" className="cm-label">
                Confirm new password
              </label>
              <input
                id="reset-password-confirmation"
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
                data-testid="submit-reset"
              >
                Reset password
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
