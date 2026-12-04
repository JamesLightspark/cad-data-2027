import { defineConfig } from "vite";

// Built into web/dist and served by `cad-cli serve` (Yesod) at /.
// In development, `npm run dev` proxies /api to a running `cad-cli serve`.
export default defineConfig({
  base: "/",
  build: { outDir: "dist", manifest: true, emptyOutDir: true },
  server: { proxy: { "/api": "http://localhost:3000" } },
});
