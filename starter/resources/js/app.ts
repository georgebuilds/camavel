import "../css/app.css";
import { createApp, h, type DefineComponent } from "vue";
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
    createApp({ render: () => h(App, props) })
      .use(plugin)
      .mount(el);
  },
});
