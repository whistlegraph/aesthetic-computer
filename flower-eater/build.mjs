// node flower-eater/build.mjs
import { mkdir, readFile, writeFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";
import { flowerEaterBundle } from "../rax/flower-eater-bundle.mjs";
import {
  address,
  validDemo,
} from "../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs";

const dir = new URL("../tmp/flower-eater/", import.meta.url);
const bundle = await flowerEaterBundle();
// Give static relative imports stable names in the file's import map.
// No server, dependency install or network permissions on the offline page.
const names = (source) =>
  source.replaceAll(
    /from "(?:\.\/|\.\.\/system\/public\/aesthetic\.computer\/lib\/flower-eater\/)([\w-]+\.mjs)"/g,
    'from "flower-eater/$1"',
  );
const imports = {};
for (const [file, content] of Object.entries(bundle.files)) {
  if (!content.text || file === bundle.manifest.entry) continue;
  imports["flower-eater/" + file] =
    "data:text/javascript;base64," + Buffer.from(names(content.text)).toString("base64");
}
const host = names(await readFile(new URL("preview.mjs", import.meta.url), "utf8"));
const page = `<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1,viewport-fit=cover">
<title>Flower Eater · Aesthetic Computer</title>
<style>
html,body{margin:0;background:#21172b;overflow:hidden;overscroll-behavior:none}
canvas{display:block;width:100vw;height:100dvh;touch-action:none;cursor:pointer;-webkit-user-select:none;user-select:none}
output{position:absolute;left:-10000px}
</style>
<script type="importmap">${JSON.stringify({ imports })}</script>
<canvas aria-label="Flower Eater" aria-describedby="help"></canvas>
<output id="help" aria-live="polite"></output>
<script id="reel" type="application/octet-stream">${bundle.files["radio.mp3"].base64}</script>
<script type="module">${host}</script>
</html>
`;
const demo = JSON.parse(await readFile(new URL("2026-12-27.flowerdemo", import.meta.url), "utf8"));
if (!validDemo(demo)) throw Error("Example walk is incompatible");
const replay = page.replace(
  '<html lang="en">',
  '<html lang="en" data-walk="' + address(demo) + '">',
);
await mkdir(dir, { recursive: true });
for (const [name, body] of [
  ["flower-eater.html", page],
  ["flower-eater.oskie", JSON.stringify(bundle)],
  ["watch.html", replay],
]) {
  const path = new URL(name, dir);
  await writeFile(path, body);
  console.log(fileURLToPath(path), Buffer.byteLength(body) + " bytes");
}
