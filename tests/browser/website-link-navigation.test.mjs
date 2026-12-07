// Use the same jump("out:…") as a confirmed Laklok chat link, inside a real AC piece.
import { chromium } from "playwright";
import assert from "node:assert/strict";
import { once } from "node:events";
import { spawn } from "node:child_process";
import { fileURLToPath } from "node:url";

const path = name => fileURLToPath(new URL(name, import.meta.url));
let server, browser;
try {
  let base = process.env.AC_TEST_URL;
  if (!base) {
    server = spawn(process.execPath, [path("./ac-static-server.mjs"), path("../../system/public/aesthetic.computer"), "0"]);
    const [line] = await once(server.stdout, "data");
    base = String(line).match(/http:\/\/localhost:\d+/)[0];
  }
  const target = "https://example.org/laklok-link-test";
  browser = await chromium.launch(process.env.AC_BROWSER_EXECUTABLE
    ? { executablePath: process.env.AC_BROWSER_EXECUTABLE } : { channel: "chrome" });
  const context = await browser.newContext({ serviceWorkers: "block" });
  await context.route("**/disks/blank.mjs*", route => route.fulfill({ contentType: "text/javascript", body: `
    export function boot({ dom }) { dom.html\`<button id="follow">Follow link</button>\`; }
    export function act({ event, jump }) {
      if (event.is("signal") && event.signal.some(s => s.type === "follow")) jump("out:${target}");
    }
  ` }));
  await context.route(target, route => route.fulfill({ contentType: "text/html", body: "<title>Destination</title>" }));
  const page = await context.newPage();
  await page.goto(base + "/blank", { waitUntil: "domcontentloaded" });
  const link = page.locator("#follow");
  await link.waitFor();
  await link.evaluate(n => n.onclick = () => window.signal({ type: "follow" }));
  await link.click();
  await page.waitForURL(target);
  assert.equal(context.pages().length, 1, "following the link opens exactly one destination");
  await page.goBack({ waitUntil: "domcontentloaded" });
  await link.waitFor();
  console.log("Website link followed in the current tab and Back returned to AC");
} finally {
  await browser?.close();
  server?.kill();
}
