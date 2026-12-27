import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";
import react from "@vitejs/plugin-react";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const melangeOutDir = path.resolve(
  __dirname,
  "../_build/default/starter-melange/frontend/output",
);

function melangeNpmResolver(appRoot, outDir) {
  const melangeNodeModules = path.join(outDir, "node_modules");
  return {
    name: "camavel-melange-npm-resolver",
    async resolveId(source, importer, options) {
      if (
        !importer ||
        source.startsWith(".") ||
        source.startsWith("/") ||
        source.startsWith("\0")
      ) {
        return null;
      }
      const melangeDirect = path.join(melangeNodeModules, source);
      if (fs.existsSync(melangeDirect) && fs.statSync(melangeDirect).isFile()) {
        return melangeDirect;
      }
      const fromImporter = await this.resolve(source, importer, {
        ...options,
        skipSelf: true,
      });
      if (fromImporter) return fromImporter;
      return this.resolve(source, path.join(appRoot, "package.json"), {
        ...options,
        skipSelf: true,
      });
    },
  };
}

export default defineConfig(({ command }) => ({
  plugins: [melangeNpmResolver(__dirname, melangeOutDir), react()],
  publicDir: false,
  base: command === "build" ? "/build/" : "/",
  resolve: {
    dedupe: ["react", "react-dom", "@inertiajs/react"],
  },
  optimizeDeps: {
    include: [
      "react",
      "react/jsx-runtime",
      "react/jsx-dev-runtime",
      "react-dom",
      "react-dom/client",
      "@inertiajs/react",
    ],
  },
  build: {
    manifest: true,
    outDir: "public/build",
    emptyOutDir: true,
    rolldownOptions: {
      input: "resources/js/app.js",
    },
  },
  server: {
    host: "127.0.0.1",
    port: 18351,
    strictPort: true,
    fs: {
      allow: [__dirname, melangeOutDir],
    },
  },
}));
