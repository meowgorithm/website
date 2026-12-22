import { defineConfig } from "vite";
import elm from "vite-plugin-elm";

const vitePort = Number(process.env.ROCHA_VITE_PORT) || 5173;

// The webserver expects stable, unhashed filenames (static/main.js and
// static/main.css); it generates its own content-hashed copies at startup.
export default defineConfig({
  plugins: [elm({ devtools: false })],
  build: {
    outDir: "static",
    emptyOutDir: true,
    rollupOptions: {
      input: "assets/js/main.js",
      output: {
        entryFileNames: "main.js",
        chunkFileNames: "main.js",
        assetFileNames: "[name].[ext]",
      },
    },
  },
  server: {
    host: true,
    port: vitePort,
    strictPort: true,
    allowedHosts: true,
    cors: true,
  },
});
