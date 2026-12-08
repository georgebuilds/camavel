import { Head, Link, usePage } from "@inertiajs/react";
import type { HomePageProps } from "../generated/types.ts";
import { routes } from "../generated/routes.ts";
import { LayoutShell } from "../components/LayoutShell.tsx";

interface LocalizedPageProps {
  locale?: string;
  translations?: Record<string, string>;
}

export default function Home(props: HomePageProps) {
  const page = usePage();
  const shared = page.props as unknown as LocalizedPageProps;
  const locale = shared.locale ?? "en_US";
  const translations = shared.translations ?? {};
  const message = (key: string, fallback: string) => translations[key] ?? fallback;

  return (
    <div data-page-component="Home" data-locale={locale}>
      <Head title="Welcome" />
      <LayoutShell
        badge="Camavel"
        brandText={props.app_name}
        brandHref={routes.home()}
        navLinks={
          <nav className="cm-nav" aria-label="Account">
            <Link href={props.login_url} className="cm-nav-link">
              {message("auth.sign_in", "Sign in")}
            </Link>
            <Link href={props.register_url} className="cm-nav-link">
              {message("auth.register", "Create account")}
            </Link>
          </nav>
        }
      >
        <section className="cm-card" data-testid="minimal-home">
          <p className="cm-principal">{locale}</p>
          <h1>{message("home.title", "A clean Camavel application")}</h1>
          <p>
            {message(
              "home.body",
              "Start building with authentication, jobs, mail, cache, and typed routes already wired.",
            )}
          </p>
          <div className="cm-actions">
            <Link href={props.register_url} className="cm-btn cm-btn-primary">
              {message("auth.register", "Create account")}
            </Link>
            <Link href={props.login_url} className="cm-btn cm-btn-secondary">
              {message("auth.sign_in", "Sign in")}
            </Link>
          </div>
        </section>
      </LayoutShell>
    </div>
  );
}
