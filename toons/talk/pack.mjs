// Build both players and the exact-frame press from the same shot list.
import { createRequire } from "node:module";
import { copyFileSync, mkdirSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { join } from "node:path";

const system = createRequire(new URL("../../system/package.json", import.meta.url));
const { build } = system("esbuild");
const source = fileURLToPath(new URL("../out/talk/", import.meta.url));
const folder = process.argv[2] || source;
mkdirSync(folder, { recursive: true });

async function bundle(file, options = {}) {
  const { outputFiles } = await build({
    entryPoints: [fileURLToPath(new URL("./" + file + ".mjs", import.meta.url))],
    bundle: true, write: false, minify: true, target: "es2022", format: "iife",
    loader: { ".mp3": "dataurl" }, ...options,
  });
  return outputFiles[0].text;
}

const html = `<!doctype html>
<html lang="en"><head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
<meta name="theme-color" content="#1d135a">
<title>Fetch! · AC Toons · Talking cut</title>
<style>
* { margin:0; padding:0; border:0 }
body { background:#191835; overflow:hidden }
button { cursor:pointer; touch-action:manipulation; -webkit-tap-highlight-color:transparent }
button:focus-visible { outline:4px solid #ffdc31; outline-offset:-4px }
#movie,canvas { display:block; width:100%; height:100% }
#movie { position:fixed; inset:0; background:none }
#caption { position:fixed; left:50%; bottom:max(6vh,env(safe-area-inset-bottom)); transform:translateX(-50%);
  box-sizing:border-box; width:max-content; max-width:84vw; background:#100c21ed; color:white; text-align:center;
  font:600 clamp(18px,4vmin,36px)/1.25 system-ui,sans-serif; padding:.25em .48em; border-radius:.28em; pointer-events:none }
#caption:empty { display:none }
#cc { position:fixed; bottom:max(12px,env(safe-area-inset-bottom)); right:max(12px,env(safe-area-inset-right));
  border:2px solid currentColor; color:white; background:#191835db; border-radius:8px;
  width:43px; height:35px; font:800 17px system-ui,sans-serif; transition:opacity .2s }
#cc[aria-pressed=true] { color:#191835; background:#ffdc31 }
#cc.hidden:not(:focus-visible):not(:hover) { opacity:0; pointer-events:none }
</style></head>
<body>
<button id="movie" aria-label="Play Fetch! Tap during the cartoon to call other pups."><canvas>Pip chases a stick through a hole in a notebook page.</canvas></button>
<div id="caption" aria-live="polite"></div>
<button id="cc" aria-label="English captions" aria-pressed="false">CC</button>
<script>${await bundle("player")}</script></body></html>`;
writeFileSync(join(folder, "Fetch.html"), html);
writeFileSync(join(source, "print.js"), await bundle("print", { globalName: "Press" }));
const disk = "// Toons, 26.12.27.01.16\n// Fetch! A talking cartoon with a WebGL chase. Tap to play.\n" +
  await bundle("disk", { format: "esm" });
writeFileSync(join(folder, "toons.mjs"), disk);
for (const name of ["Fetch.vtt", "Fetch.mp3"]) {
  if (join(folder, name) !== join(source, name)) copyFileSync(join(source, name), join(folder, name));
}
console.log("Web player", Buffer.byteLength(html), "bytes · AC piece", Buffer.byteLength(disk), "bytes");
