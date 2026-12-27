import { readdirSync, mkdirSync, existsSync } from "node:fs";
import { join, resolve } from "node:path";

const rawDir = resolve(process.argv[2] ?? "assets/raw");
const distDir = resolve(process.argv[3] ?? "assets/dist");

if (!existsSync(rawDir)) {
  throw new Error(`Missing Eliscript output directory: ${rawDir}`);
}

mkdirSync(distDir, { recursive: true });

const entries = readdirSync(rawDir)
  .filter((name) => name.endsWith(".mjs"))
  .map((name) => join(rawDir, name));

if (entries.length === 0) {
  throw new Error(`No .mjs entrypoints found in ${rawDir}`);
}

const result = await Bun.build({
  entrypoints: entries,
  outdir: distDir,
  target: "browser",
  format: "esm",
  sourcemap: "linked",
  naming: "[name].mjs",
});

if (!result.success) {
  for (const log of result.logs) {
    console.error(log);
  }
  process.exit(1);
}

console.log(`Bundled ${entries.length} module(s) into ${distDir}`);
