import "../css/app.css";
import { createApp, createSSRApp, h, type DefineComponent } from "vue";
import { createInertiaApp } from "@inertiajs/vue3";

const pages = import.meta.glob<{ default: DefineComponent }>("./pages/**/*.vue", {
  eager: true,
});

createInertiaApp({
  id: "app",
  resolve: (name: string) => {
    const mod = pages[`./pages/${name}.vue`];
    if (!mod) {
      throw new Error(`Unknown Inertia page component: ${name}`);
    }
    return mod.default;
  },
  setup({ el, App, props, plugin }) {
    const factory =
      el.dataset.serverRendered === "true" ? createSSRApp : createApp;
    factory({ render: () => h(App, props) })
      .use(plugin)
      .mount(el);
  },
});
