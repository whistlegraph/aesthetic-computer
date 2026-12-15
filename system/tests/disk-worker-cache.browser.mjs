// The page can warm a hashed disk worker before the service worker claims it.
// A second sheet still needs its own self.location, including on the first miss.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { once } from "node:events";
import { readFile } from "node:fs/promises";
import { createServer } from "node:http";
import { chromium } from "playwright";

const sw = await readFile(new URL("../public/sw.js", import.meta.url));
const query = "?noauth=true&mime=1&reel=1&nogap=true&nosource=true";
const first = "/aesthetic.computer/lib/disk.worker.123456789abc.mjs";
const second = first.replace("123456789abc", "123456789abd");
const body = "postMessage({search:location.search, path:location.pathname});";
const hash = createHash("sha1")
  .update("blob " + body.length + "\0" + body)
  .digest("hex");
const requests = [];
const server = createServer((request, response) => {
  const url = new URL(request.url, "http://localhost");
  if (url.pathname === "/") {
    return response
      .writeHead(200, { "Content-Type": "text/html" })
      .end("<!doctype html><title>Disk test</title>");
  }
  const js = { "Content-Type": "text/javascript" };
  if (url.pathname === "/sw.js") return response.writeHead(200, js).end(sw);
  if (url.pathname === first || url.pathname === second) {
    requests.push(request.url);
    if (request.headers.range) {
      return response
        .writeHead(206, { ...js, "Content-Range": "bytes 0-3/" + body.length })
        .end(body.slice(0, 4));
    }
    return response
      .writeHead(200, {
        ...js,
        "Cache-Control": "public, max-age=31536000, immutable",
      })
      .end(body);
  }
  // Keep the real service worker's precache install intact.
  response.writeHead(200, js).end("");
});
server.listen(0, "127.0.0.1");
await once(server, "listening");
const origin = "http://127.0.0.1:" + server.address().port;
let browser;
try {
  browser = await chromium.launch({ channel: "chrome" });
  for (const pinned of [false, true]) {
    requests.length = 0;
    const context = await browser.newContext();
    const page = await context.newPage();
    await page.goto(origin);
    const result = await page.evaluate(
      async ({ pinned, hash, first, second, query }) => {
        const worker = (url) =>
          new Promise((resolve, reject) => {
            const w = new Worker(url, { type: "module" });
            w.onmessage = (e) => {
              w.terminate();
              resolve(e.data);
            };
            w.onerror = () => {
              w.terminate();
              reject(Error("Worker failed to load"));
            };
          });
        if (pinned) {
          const meta = await caches.open("ac-meta");
          await meta.put(
            "/__ac/build/active",
            new Response(
              JSON.stringify({
                commit: "fixture",
                hashChars: hash.length,
                files: { [first]: hash, [second]: hash },
              }),
            ),
          );
        }
        await (await fetch(first, { mode: "same-origin" })).arrayBuffer();
        const root = await worker(first + "#1");
        const claimed = new Promise((resolve) =>
          navigator.serviceWorker.addEventListener("controllerchange", resolve, { once: true }),
        );
        await navigator.serviceWorker.register("/sw.js");
        await navigator.serviceWorker.ready;
        if (!navigator.serviceWorker.controller) await claimed;
        await (await fetch(first + query, { mode: "same-origin" })).arrayBuffer();
        const reel = await worker(first + query + "#2");
        const again = await worker(first + "#3");
        const changed = await worker(second + query + "#4");
        const range = await fetch(first + "?partial=1", { headers: { Range: "bytes=0-3" } });
        return { root, reel, again, changed, range: range.status };
      },
      { pinned, hash, first, second, query },
    );
    assert.deepEqual(result, {
      root: { search: "", path: first },
      reel: { search: query, path: first },
      again: { search: "", path: first },
      changed: { search: query, path: second },
      range: 206,
    });
    assert.deepEqual(requests, [first, second, first + "?partial=1"]);
    console.log(pinned ? "Pinned build passed" : "Cold cache passed");
    await context.close();
  }
} finally {
  await browser?.close();
  server.close();
}
