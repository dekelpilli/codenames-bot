import { defineConfig } from "cf/config";

export default defineConfig({
  worker: {
    name: "codenames-helper",
    domains: ["codenames.dekelpilli.com"],
    compatibilityDate: "2026-12-27",
  },
});
