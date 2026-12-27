import path from "node:path";
import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";
import react from "@vitejs/plugin-react";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

export default defineConfig(({ command }) => ({
  plugins: [react()],
  publicDir: false,
  base: command === "build" ? "/build/" : "/",
  resolve: {
    alias: {
      "@": path.resolve(__dirname, "resources/js"),
    },
  },
  build: {
    manifest: true,
    outDir: "public/build",
    emptyOutDir: true,
    rolldownOptions: {
      input: "resources/js/app.tsx",
    },
  },
  server: {
    host: "127.0.0.1",
    port: 18352,
    strictPort: true,
  },
}));
