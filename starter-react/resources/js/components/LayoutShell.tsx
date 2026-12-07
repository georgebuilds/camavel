import type { ReactNode } from "react";
import { Link } from "@inertiajs/react";
import { routes } from "../generated/routes.ts";
import { useAuthEmail } from "../lib/pageHelpers.ts";

export interface LayoutShellProps {
  badge: string;
  brandText?: string;
  brandHref?: string;
  navLinks?: ReactNode;
  children: ReactNode;
}

export function LayoutShell({
  badge,
  brandText = "Camavel Publishing",
  brandHref = routes.postsIndex(),
  navLinks,
  children,
}: LayoutShellProps) {
  const authEmail = useAuthEmail();

  return (
    <div>
      <header className="cm-topbar">
        <div className="cm-topbar-inner">
          <div className="cm-brand-group">
            <Link href={brandHref} className="cm-brand">
              {brandText}
            </Link>
            <span className="cm-badge">{badge}</span>
          </div>
          {navLinks}
          {authEmail && (
            <span className="cm-principal" data-testid="auth-email">
              {authEmail}
            </span>
          )}
        </div>
      </header>
      <main className="cm-shell">{children}</main>
    </div>
  );
}
