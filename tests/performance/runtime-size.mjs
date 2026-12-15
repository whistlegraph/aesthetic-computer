// Static entry graphs, never a prediction of which dynamic imports run.
// Compare one ESM bundle with tree shaking on/off at fixed minification.
import { createHash } from "node:crypto";
import { createRequire } from "node:module";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { resolve, relative, join, basename } from "node:path";
import { gzipSync, brotliCompressSync, constants } from "node:zlib";

const root = resolve(process.argv[2] || ".");
const out = process.argv[3];
if (out) mkdirSync(out, { recursive: true });
const require = createRequire(new URL("../../system/package.json", import.meta.url));
const esbuild = require("esbuild");
const ac = "system/public/aesthetic.computer";
const lib = ac + "/lib";
const entries = {
  rax: "rax/client.mjs",
  boot: ac + "/boot.mjs",
  bios: ac + "/bios.mjs",
  disk: lib + "/disk.mjs",
  prompt: ac + "/disks/prompt.mjs",
  notepat: ac + "/disks/notepat.mjs",
};
// Match the virtual module names served by rax/server.mjs.
const aliases = {
  "radio-stream": "system/public/ac-radio/stream.mjs",
  "tape-strings": lib + "/pitch-string.mjs",
  "tape-stretch": lib + "/sound/tape-stretch.mjs",
  "lib/baked-tape": lib + "/baked-tape.mjs",
  "director-account": "aesel/src/account-access.mjs",
  "handle-font": lib + "/pixel-font-data.mjs",
  qr: ac + "/dep/@akamfoad/qr/qr.mjs",
  "object-compiler": "xbox/live/object-lisp.mjs",
  ...Object.fromEntries(
    [
      "aesel-guide-sprite",
      "chunky-font",
      "gamepad",
      "drone-controls",
      "note-colors",
      "rax-audience",
      "visit-model",
      "hud-pack",
      "vox",
      "scratch-physics",
      "pmove",
    ].map((n) => [n, lib + "/" + n + ".mjs"]),
  ),
};
const resolveRuntime = {
  name: "runtime-paths",
  setup(build) {
    build.onResolve({ filter: /.*/ }, (args) => {
      const spec = args.path;
      if (args.kind === "dynamic-import" || ["url", "module", "https"].includes(spec))
        return { path: spec, external: true };
      const path = relative(root, resolve(args.resolveDir || root, spec));
      if (path.startsWith("rax/ac/")) {
        const [file, suffix] = path.slice(7).split("?");
        return {
          path: resolve(root, ac, file),
          suffix: suffix ? "?" + suffix : "",
        };
      }
      if (path.startsWith("rax/") && path.endsWith(".mjs")) {
        const key = path.slice(4, -4);
        const file =
          aliases[key] ?? (key.startsWith("engine/") ? "xbox/live/" + basename(path) : null);
        if (file) return { path: resolve(root, file) };
      }
      if (spec.startsWith("/aesthetic.computer/"))
        return { path: resolve(root, "system/public" + spec) };
    });
  },
};
function brotli(bytes, quality) {
  return brotliCompressSync(bytes, {
    params: { [constants.BROTLI_PARAM_QUALITY]: quality },
  }).length;
}
function sizes(bytes) {
  return {
    raw: bytes.length,
    gzip6: gzipSync(bytes, { level: 6 }).length,
    br5: brotli(bytes, 5),
  };
}
const read = (path) => readFileSync(join(root, path.split("?")[0]));
function total(values) {
  return Object.fromEntries(
    ["raw", "gzip6", "br5"].map((k) => [k, values.reduce((s, v) => s + v[k], 0)]),
  );
}
async function measure(name, entry) {
  const worker = name === "disk";
  const variants = {};
  const contribution = {};
  let inputs, matched;
  for (const [label, treeShaking, minify] of [
    ["bundle", false, false],
    ["shaken", true, false],
    ["min", false, true],
    ["minShaken", true, true],
  ]) {
    const build = await esbuild.build({
      absWorkingDir: worker ? join(root, "system") : root,
      entryPoints: [worker ? entry.slice(7) : entry],
      bundle: true,
      write: false,
      metafile: true,
      platform: "browser",
      format: "esm",
      target: "es2022",
      treeShaking,
      minify,
      legalComments: "none",
      plugins: [resolveRuntime],
      logLevel: "silent",
    });
    const bytes = Buffer.from(build.outputFiles[0].text.replace(/[ \t]+$/gm, ""));
    variants[label] = sizes(bytes);
    if (worker && treeShaking) variants[label].br11 = brotli(bytes, 11);
    if (out && label === "minShaken")
      writeFileSync(join(out, name + ".mjs"), bytes, { flag: "wx" });
    if (worker && treeShaking && !matched?.identical) {
      const manifest = JSON.parse(read(lib + "/disk-worker-manifest.json"));
      const identical =
        bytes.length === manifest.bytes &&
        createHash("sha256").update(bytes).digest("hex") === manifest.sha256;
      matched = {
        filename: manifest.filename,
        bytes: manifest.bytes,
        identical,
        variant: identical ? label : null,
      };
    }
    const paths = Object.keys(build.metafile.inputs);
    inputs = paths.map((p) => (worker ? "system/" : "") + p);
    const output = Object.values(build.metafile.outputs)[0];
    for (const [i, path] of inputs.entries()) {
      (contribution[path] ??= {})[label] = output.inputs[paths[i]]?.bytesInOutput ?? 0;
    }
  }
  const files = inputs
    .map((path) => ({ path, ...sizes(read(path)), ...contribution[path] }))
    .sort((a, b) => b.raw - a.raw);
  const minFiles = [];
  for (const { path } of files) {
    const { code } = await esbuild.transform(read(path), {
      format: "esm",
      target: "es2022",
      minify: true,
      treeShaking: false,
      legalComments: "none",
    });
    minFiles.push(sizes(Buffer.from(code)));
  }
  return {
    count: files.length,
    source: total(files),
    minFiles: total(minFiles),
    ...variants,
    matched,
    files,
  };
}
const graphs = {};
for (const [name, entry] of Object.entries(entries)) {
  try {
    graphs[name] = await measure(name, entry);
  } catch (e) {
    console.error(name, e.errors?.slice(0, 10).map((x) => [x.location?.file, x.text]) ?? e.message);
    process.exitCode = 1;
  }
}
console.log(JSON.stringify({ esbuild: esbuild.version, graphs }, null, 2));
