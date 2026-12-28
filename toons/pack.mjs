// Like a movie file with its own playhead. No server, downloads or authoring app.
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { copyFileSync, writeFileSync, mkdirSync } from "node:fs";
import { join } from "node:path";
import { createCanvas } from "canvas";
import { card, chaseLoop, fps, still } from "../system/public/aesthetic.computer/disks/toons.mjs";

const system = createRequire(new URL("../system/package.json", import.meta.url));
const { build } = system("esbuild");
const { GIFEncoder, quantize, applyPalette } = system("gifenc");
const folder = process.argv[2] || "toons/out";
const piece = new URL("../system/public/aesthetic.computer/disks/toons.mjs", import.meta.url);
const { outputFiles } = await build({
  entryPoints: [fileURLToPath(new URL("./player.mjs", import.meta.url))],
  bundle: true, write: false, minify: true, target: "es2022", format: "iife",
});
const html = `<!doctype html>
<html lang="en"><head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
<meta name="theme-color" content="#223cb6">
<title>Fetch! · AC Toons</title>
<style>
* { margin:0; padding:0; border:0 }
body { background:#191835; overflow:hidden }
button,canvas { display:block; width:100%; height:100% }
button { position:fixed; inset:0; cursor:pointer; background:none; touch-action:manipulation; -webkit-tap-highlight-color:transparent }
button:focus-visible { outline:4px solid #ffdc31; outline-offset:-5px }
</style></head>
<body><button aria-label="Play Fetch! Tap during the cartoon to call another pup."><canvas>A dog chases a stick drawn by a pencil.</canvas></button>
<script>${outputFiles[0].text}</script></body></html>`;
mkdirSync(folder, { recursive: true });
writeFileSync(join(folder, "Fetch.html"), html);
console.log(join(folder, "Fetch.html"), Buffer.byteLength(html), "bytes");
copyFileSync(piece, join(folder, "toons.mjs"));
copyFileSync(new URL("./README.md", import.meta.url), join(folder, "README.md"));

for (const [name, w, h, draw] of [
  ["Fetch", 1080, 1080, still],
  ["Card", 1200, 630, card],
  ["Icon", 256, 256, ctx => card(ctx, true)],
]) {
  const page = createCanvas(w, h);
  draw(page.getContext("2d"));
  writeFileSync(join(folder, name + ".png"), page.toBuffer());
}

// Hold the gallop on twos. GIF ticks are hundredths, so round the boundaries
// instead of rounding every delay to 80 ms and losing 40 ms per loop.
const size = 480, gif = GIFEncoder();
const ctx = createCanvas(size, size).getContext("2d");
const centis = i => Math.round(200 * i / fps);
let palette, previous;
for (let i = 0; i < fps / 2; i++) {
  chaseLoop(ctx, i * 2);
  const { data } = ctx.getImageData(0, 0, size, size);
  palette ??= quantize(data, 255);
  // Preserve the painted title and only send the changing pixels after cel 1.
  const indices = applyPalette(data, palette);
  const delta = indices.slice();
  if (previous) {
    for (let j = 0; j < delta.length; j++) {
      if (indices[j] === previous[j]) delta[j] = palette.length;
    }
  }
  gif.writeFrame(delta, size, size, {
    palette: i === 0 ? [...palette, [0, 0, 0]] : undefined,
    transparent: i !== 0, transparentIndex: palette.length, dispose: 1,
    delay: 10 * (centis(i + 1) - centis(i)), repeat: 0,
  });
  previous = indices;
}
gif.finish();
writeFileSync(join(folder, "Fetch.gif"), gif.bytes());
