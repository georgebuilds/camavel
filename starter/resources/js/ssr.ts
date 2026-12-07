import { createSSRApp, h, type DefineComponent } from "vue";
import { renderToString } from "vue/server-renderer";
import { createInertiaApp } from "@inertiajs/vue3";
import createServer from "@inertiajs/vue3/server";

const pages = import.meta.glob<{ default: DefineComponent }>(
  "./pages/**/*.vue",
  { eager: true },
);

const runtimeEnv = (
  globalThis as {
    process?: { env?: Record<string, string | undefined> };
  }
).process?.env;
const port = Number(runtimeEnv?.CAMAVEL_INERTIA_SSR_PORT ?? "13714");

createServer(
  (page) =>
    createInertiaApp({
      page,
      render: renderToString,
      resolve: (name: string) => {
        const mod = pages[`./pages/${name}.vue`];
        if (!mod) {
          throw new Error(`Unknown Inertia page component: ${name}`);
        }
        return mod.default;
      },
      setup({ App, props, plugin }) {
        return createSSRApp({ render: () => h(App, props) }).use(plugin);
      },
    }),
  { port, host: "127.0.0.1" },
);
