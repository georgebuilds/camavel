import "@vitejs/plugin-react/preamble";
import "../css/app.css";
import { createRoot } from "react-dom/client";
import { createInertiaApp } from "@inertiajs/react";
import type { ComponentType } from "react";

type PageModule = { default: ComponentType<Record<string, unknown>> };

const pages = import.meta.glob<PageModule>("./pages/**/*.tsx", {
  eager: true,
});

createInertiaApp({
  id: "app",
  resolve: (name: string) => {
    const mod = pages["./pages/" + name + ".tsx"];
    if (!mod) {
      throw new Error("Unknown Inertia page component: " + name);
    }
    return mod.default;
  },
  setup({ el, App, props }) {
    createRoot(el).render(<App {...props} />);
  },
});
