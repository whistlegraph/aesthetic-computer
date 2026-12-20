#!/usr/bin/env node
import { createHash } from "node:crypto";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { prepareRozAssets } from "../../graph/roz-assets.mjs";
import { ROZ_SOURCE } from "../../graph/roz-plan.mjs";
import { ROZ_SOURCE as trampoline } from "../../../rax/roz-wallpaper.mjs";
import { checkTables, encodeTables, side, spins } from "./tables.mjs";

if (ROZ_SOURCE !== trampoline) throw new Error("The graph and Rax use different $roz programs");
const { maps } = prepareRozAssets(side, side);
const input = encodeTables(maps);
const args = process.argv.slice(2);
const bowl = args[1] === "--bowl";
if (!args.length || args.length > 3 || (args.length !== 1 && (!bowl || args[0] === "--input"))) {
  throw new Error("Use --input or (--js | fused.bin) [--bowl [capture.png]]");
}
if (args[0] === "--input") {
  process.stdout.write(input);
} else {
  const js = args[0] === "--js";
  const output = js
    ? Buffer.concat(spins.map(n => Buffer.from(maps.zoom.map(i => maps["spin:" + n][i]).buffer)))
    : await readFile(args[0]);
  const { reversedDifferences } = checkTables(input, output);
  const linux = process.platform === "linux";
  const launch = {
    executablePath: process.env.CHROME_BIN || (linux ? "/usr/bin/google-chrome" : undefined),
    headless: false, args: linux ? [
      "--enable-unsafe-webgpu", "--ozone-platform=x11", "--enable-gpu", "--ignore-gpu-blocklist",
      "--enable-features=Vulkan", "--use-vulkan=native", "--use-angle=vulkan",
    ] : [],
  };
  const result = bowl ? await (await import("./bowl.mjs")).runBowl(output, launch, args[2]) : await runGPU(output, launch);
  console.log(JSON.stringify({
    tables: js ? "JS reference only" : "supplied file", reversedDifferences,
    sha256: createHash("sha256").update(output).digest("hex"), ...result,
  }, null, 2));
}

async function runGPU(output, launch) {
  const { default: puppeteer } = await import("puppeteer");
  const { build } = createRequire(new URL("../../../system/package.json", import.meta.url))("esbuild");
  const shader = async name => JSON.stringify(await readFile(new URL("../../graph/" + name, import.meta.url), "utf8"));
  const bundle = await build({
    entryPoints: [fileURLToPath(new URL("./probe.mjs", import.meta.url))],
    bundle: true, write: false, format: "esm", platform: "browser", minify: true,
    external: ["https", "url", "module"],
    define: { ROZ_GRAPH_SHADER: await shader("roz-graph.wgsl"), ROZ_DISPLAY_SHADER: await shader("roz-present.wgsl") },
  });
  const dir = await mkdtemp(join(tmpdir(), "roz-gpu-"));
  let browser;
  try {
    const path = join(dir, "probe.html");
    await writeFile(path, '<!doctype html><meta charset="utf-8"><body><script type="module">' +
      bundle.outputFiles[0].text.replaceAll("</script", "<\\/script") + "</script>");
    browser = await puppeteer.launch(launch);
    const page = await browser.newPage();
    await page.setOfflineMode(true);
    await page.goto(pathToFileURL(path).href);
    return await page.evaluate(data => window.probe(data), output.toString("base64"));
  } finally {
    await browser?.close();
    await rm(dir, { recursive: true, force: true });
  }
}
