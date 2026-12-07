import type { FormEvent } from "react";
import { Head, Link, useForm } from "@inertiajs/react";
import type { ForgotPasswordPageProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useErrorBag, useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function AuthForgotPassword(props: ForgotPasswordPageProps) {
  const form = useForm({
    email: "",
  });

  const flashSuccess = useFlashString("success");
  const flashWarning = useFlashString("warning");
  const bagErrors = useErrorBag("authForgot");
  const emailError = bagErrors.email || form.errors.email;

  function submitForgot(ev: FormEvent) {
    ev.preventDefault();
    form.post(props.action_url, {
      errorBag: "authForgot",
      preserveScroll: true,
    });
  }

  return (
    <div data-page-component="Auth/ForgotPassword">
      <Head title="Forgot password" />
      <LayoutShell
        badge="Inertia v3 + React"
        brandText="Camavel"
        brandHref={routes.loginShow()}
        navLinks={
          <nav className="cm-nav" aria-label="Authentication">
            <Link href={props.login_url} className="cm-nav-link">
              Sign in
            </Link>
            <a href={routes.htmlForgotPasswordShow()} className="cm-nav-link">
              HTMX Companion
            </a>
          </nav>
        }
      >
        <section className="cm-card cm-auth-card">
          <h1>Forgot password</h1>

          {flashSuccess && (
            <div role="status" className="cm-flash cm-flash-success" data-testid="flash-success">
              {flashSuccess}
            </div>
          )}

          {flashWarning && (
            <div role="alert" className="cm-alert-warn" data-testid="flash-warning">
              {flashWarning}
            </div>
          )}

          <form onSubmit={submitForgot} data-testid="forgot-password-form" noValidate>
            <div className="cm-field">
              <label htmlFor="forgot-email" className="cm-label">
                Email
              </label>
              <input
                id="forgot-email"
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

            <div className="cm-actions">
              <button
                type="submit"
                className="cm-btn cm-btn-primary"
                disabled={form.processing}
                data-testid="submit-forgot"
              >
                Send reset link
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
