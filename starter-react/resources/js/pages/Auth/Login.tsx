import type { FormEvent } from "react";
import { Head, Link, useForm } from "@inertiajs/react";
import type { LoginPageProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useErrorBag, useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function AuthLogin(props: LoginPageProps) {
  const form = useForm({
    email: "",
    password: "",
    remember_me: false,
    intended: props.intended_path ?? "",
  });

  const flashSuccess = useFlashString("success");
  const bagErrors = useErrorBag("authLogin");
  const emailError = bagErrors.email || form.errors.email;
  const passwordError = bagErrors.password || form.errors.password;

  function submitLogin(ev: FormEvent) {
    ev.preventDefault();
    form.post(props.action_url, {
      errorBag: "authLogin",
      preserveScroll: true,
      onFinish: () => {
        form.reset("password");
      },
    });
  }

  return (
    <div data-page-component="Auth/Login">
      <Head title="Sign in" />
      <LayoutShell
        badge="Inertia v3 + React"
        brandText="Camavel"
        brandHref={routes.loginShow()}
        navLinks={
          <nav className="cm-nav" aria-label="Authentication">
            <Link href={routes.loginShow()} className="cm-nav-link is-active">
              Sign in
            </Link>
            <Link href={props.register_url} className="cm-nav-link">
              Create account
            </Link>
            <a href={routes.htmlLoginShow()} className="cm-nav-link">
              HTMX Companion
            </a>
          </nav>
        }
      >
        <section className="cm-card cm-auth-card">
          <h1>Sign in</h1>

          {flashSuccess && (
            <div role="status" className="cm-flash cm-flash-success" data-testid="flash-success">
              {flashSuccess}
            </div>
          )}

          {props.retry_after_seconds !== null && (
            <div role="alert" className="cm-alert-warn" data-testid="retry-after-banner">
              Too many sign-in attempts. Please wait {props.retry_after_seconds} seconds before
              trying again.
            </div>
          )}

          {props.intended_path && (
            <p className="cm-post-meta" data-testid="intended-path-note">
              Sign in to continue to {props.intended_path}.
            </p>
          )}

          <form onSubmit={submitLogin} data-testid="login-form" noValidate>
            <div className="cm-field">
              <label htmlFor="login-email" className="cm-label">
                Email
              </label>
              <input
                id="login-email"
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
              <div className="cm-label-row">
                <label htmlFor="login-password" className="cm-label">
                  Password
                </label>
                <Link
                  href={props.forgot_password_url}
                  className="cm-nav-link"
                  data-testid="forgot-password-link"
                >
                  Forgot password?
                </Link>
              </div>
              <input
                id="login-password"
                type="password"
                autoComplete="current-password"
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

            <label className="cm-check-row">
              <input
                type="checkbox"
                checked={form.data.remember_me}
                onChange={(ev) => form.setData("remember_me", ev.target.checked)}
                data-testid="input-remember-me"
              />
              <span>Keep me signed in for 30 days</span>
            </label>

            <div className="cm-actions">
              <button
                type="submit"
                className="cm-btn cm-btn-primary"
                disabled={form.processing}
                data-testid="submit-login"
              >
                Sign in
              </button>
              <Link href={props.register_url} className="cm-btn cm-btn-secondary">
                Create account
              </Link>
            </div>
          </form>
        </section>
      </LayoutShell>
    </div>
  );
}
