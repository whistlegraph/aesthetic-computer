// node toolchain/ships/preview.mjs — run uni's standalone page and a local Rax room on one origin.
// SHIPS_AC=1 also serves the AC runtime from this checkout on SHIPS_PORT+1, with no
// build step: the prompt, uni as a piece, and rax under them (prompt → uni → rax → uni).
import { createServer } from "node:http";
import { readFile } from "node:fs/promises";
import { createRaxServer } from "../../rax/server.mjs";

const port = Number(process.env.SHIPS_PORT || 17855);
const rax = createRaxServer({ prefix: "/rax", listHandles: async () => [] });
const root = "/aesthetic.computer/uni/";
const files = new Map([
  ["uni/references.html","text/html"], ["uni/reference-cassini.jpg","image/jpeg"], ["uni/reference-lens.jpg","image/jpeg"],
  ["uni/index.html", "text/html"],
  ...["uni/uni","uni/flight","uni/atlas","uni/cockpit","uni/sky","uni/solids","lib/drone-controls","lib/gamepad",
    "lib/frame-chart","lib/pixel-frame","lib/gpu-sky","lib/gpu-splats","lib/gpu-frame","lib/gpu-frame-renderer","lib/kidlisp-mesh","lib/pixel-font-data"]
    .map(name => [name+".mjs", "text/javascript"]),
]);
const assets = new URL("../../system/public/aesthetic.computer/", import.meta.url);
const server = createServer(async (req, res) => {
  const path = new URL(req.url, "http://localhost").pathname;
  if (path === "/rax" || path.startsWith("/rax/")) return rax.handle(req, res);
  if (path === "/" || path === "/ships" || path === "/ships/") {
    res.writeHead(302,{Location:"/uni"}).end(); return;
  }
  if (path.startsWith("/aesthetic.computer/ships/")) {
    const leaf=path.split("/").pop();
    res.writeHead(302,{Location:leaf==="references.html"?"/uni/references":"/uni"}).end(); return;
  }
  if (path === "/uni/references") { res.writeHead(302,{Location:root+"references.html"}).end(); return; }
  if (/^\/uni(?:~(?:dark|light|ambient))?\/?$/.test(path)) {
    const source=await readFile(new URL("uni/index.html",assets),"utf8");
    res.writeHead(200,{"Content-Type":"text/html","Cache-Control":"no-store"}).end(source.replace('src="./uni.mjs"','src="'+root+'uni.mjs"'));
    return;
  }
  const file = path.slice("/aesthetic.computer/".length);
  if (!path.startsWith("/aesthetic.computer/") || !files.has(file)) { res.writeHead(404).end(); return; }
  try {
    const bytes = await readFile(new URL(file, assets));
    res.writeHead(200, { "Content-Type": files.get(file), "Cache-Control": "no-store" }).end(bytes);
  } catch { res.writeHead(404).end(); }
});
rax.attach(server);
server.listen(port, "127.0.0.1", () => console.log("uni at http://127.0.0.1:" + port + "/uni"));
const closing = [() => rax.close(), () => server.close()];
if (process.env.SHIPS_AC) closing.push(await runtime(port+1));
for (const signal of ["SIGINT", "SIGTERM"]) process.once(signal, async () => {
  for (const close of closing) await close();
});

// The AC runtime as lith serves it: the page shell from the index function,
// the files under system/public, and rax at /rax. No API, no session server.
async function runtime(port) {
  const { stat } = await import("node:fs/promises");
  process.env.CONTEXT = "dev";
  process.chdir(new URL("../../system/", import.meta.url).pathname); // the index function reads pieces from here
  const { handler } = await import("../../system/netlify/functions/index.mjs");
  const room = createRaxServer({ prefix: "/rax", listHandles: async () => [] });
  const pub = new URL("../../system/public", import.meta.url).pathname;
  const types = { mjs:"text/javascript", js:"text/javascript", html:"text/html", css:"text/css", json:"application/json",
    png:"image/png", jpg:"image/jpeg", svg:"image/svg+xml", woff2:"font/woff2", woff:"font/woff", wasm:"application/wasm",
    ico:"image/x-icon", gz:"application/gzip", webp:"image/webp", mp3:"audio/mpeg", m4a:"audio/mp4", ogg:"audio/ogg", txt:"text/plain" };
  const ac = createServer(async (req, res) => {
    const url = new URL(req.url, "http://127.0.0.1:"+port), path = decodeURIComponent(url.pathname);
    if (path === "/rax" || path.startsWith("/rax/")) return room.handle(req, res);
    if (path.startsWith("/api/") || path.startsWith("/.netlify/") || path.includes("..")) { res.writeHead(404).end(); return; }
    const file = pub+path;
    if ((await stat(file).catch(() => null))?.isFile()) {
      res.writeHead(200, { "Content-Type": types[path.split(".").pop()] || "application/octet-stream", "Cache-Control": "no-store" });
      res.end(await readFile(file)); return;
    }
    if (/\.[a-z0-9]{2,5}$/i.test(path)) { res.writeHead(404).end(); return; }
    const page = await handler({ path, rawUrl: url.href, httpMethod: req.method, headers: req.headers,
      queryStringParameters: Object.fromEntries(url.searchParams), multiValueQueryStringParameters: {} }, { clientContext: {} });
    res.writeHead(page.statusCode === 404 ? 200 : page.statusCode, { ...page.headers, "Cache-Control": "no-store" }).end(page.body);
  });
  room.attach(ac);
  ac.listen(port, "127.0.0.1", () => console.log("AC runtime at http://127.0.0.1:" + port + "/prompt"));
  return async () => { await room.close(); ac.close(); };
}
