import { usePage } from "@inertiajs/react";
import type { VersionConflictFlash } from "../generated/patch.ts";

interface PageWithFlash {
  flash?: Record<string, unknown>;
  props: Record<string, unknown>;
}

export function useFlashRecord(): Record<string, unknown> {
  const page = usePage() as unknown as PageWithFlash;
  return page.flash ?? {};
}

export function useFlashString(key: string): string | null {
  const flash = useFlashRecord();
  const value = flash[key];
  return typeof value === "string" ? value : null;
}

export function useConflictFlash(): VersionConflictFlash | null {
  const flash = useFlashRecord();
  const raw = flash.conflict as Partial<VersionConflictFlash> | undefined;
  if (
    raw &&
    typeof raw.resource === "string" &&
    typeof raw.id === "string" &&
    typeof raw.expectedVersion === "number" &&
    typeof raw.actualVersion === "number"
  ) {
    return {
      resource: raw.resource,
      id: raw.id,
      expectedVersion: raw.expectedVersion,
      actualVersion: raw.actualVersion,
    };
  }
  return null;
}

export function useErrorBag(bagName: string): Record<string, string> {
  const page = usePage();
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.[bagName] as Record<string, string> | undefined;
  return bag ?? {};
}

export function useTopLevelErrors(): Record<string, string> {
  const page = usePage();
  const errs = page.props.errors as Record<string, unknown> | undefined;
  if (!errs) {
    return {};
  }
  const out: Record<string, string> = {};
  for (const [k, v] of Object.entries(errs)) {
    if (typeof v === "string") {
      out[k] = v;
    }
  }
  return out;
}

export function useAuthEmail(): string | null {
  const page = usePage();
  const auth = page.props.auth as { user?: { email?: string } | null } | undefined;
  const email = auth?.user?.email;
  return typeof email === "string" && email.length > 0 ? email : null;
}
