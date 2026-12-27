import "@vitejs/plugin-react/preamble";
import "../css/app.css";
import { createRoot } from "react-dom/client";
import { createInertiaApp } from "@inertiajs/react";
import type { ComponentType } from "react";

type PageModule = { default: ComponentType<Record<string, unknown>> };

const pages = import.meta.glob<PageModule>("./pages/**/*.tsx");

createInertiaApp({
  id: "app",
  resolve: async (name: string) => {
    const loadPage = pages["./pages/" + name + ".tsx"];
    if (!loadPage) {
      throw new Error("Unknown Inertia page component: " + name);
    }
    return (await loadPage()).default;
  },
  setup({ el, App, props }) {
    createRoot(el).render(<App {...props} />);
  },
});
