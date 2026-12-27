import { defineConfig } from "vite";
import vue from "@vitejs/plugin-vue";

export default defineConfig(({ command }) => ({
  plugins: [vue()],
  publicDir: false,
  base: command === "build" ? "/build/" : "/",
  build: {
    manifest: true,
    outDir: "public/build",
    emptyOutDir: true,
    rolldownOptions: {
      input: "resources/js/app.ts",
    },
  },
  server: {
    host: "127.0.0.1",
    port: 18350,
    strictPort: true,
  },
}));
