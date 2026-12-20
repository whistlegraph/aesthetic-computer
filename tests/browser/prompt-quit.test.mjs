import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const file = path => fileURLToPath(new URL(path, import.meta.url));
const server = spawn(process.execPath, [
  file("./ac-static-server.mjs"), file("../../system/public/aesthetic.computer"), "0",
]);
let browser;
try {
  const [line] = await once(server.stdout, "data");
  const base = String(line).match(/http:\/\/localhost:\d+/)[0];
  browser = await chromium.launch({ channel: "chrome" });
  const context = await browser.newContext({ serviceWorkers: "block" });
  context.setDefaultTimeout(20000);
  await context.addInitScript(() => {
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function (message, ...args) {
      if (message?.type === "notice") window.lastNotice = message.content;
      return post.call(this, message, ...args);
    };
  });
  const tab = await context.newPage();
  await tab.goto(base + "/prompt", { waitUntil: "domcontentloaded" });
  const opening = tab.waitForEvent("popup");
  await tab.evaluate(url => window.open(url), base + "/quit");
  const popup = await opening;
  await popup.waitForFunction(() => document.querySelector("#software-keyboard-input")?.value === "quit");

  const closed = popup.waitForEvent("close");
  await popup.locator("#software-keyboard-input").press("Enter");
  await closed;
  assert.equal(tab.isClosed(), false);

  // A manually opened tab with multiple documents in its history refuses close().
  await tab.goto(base + "/prompt~exit", { waitUntil: "domcontentloaded" });
  await tab.waitForFunction(() => document.querySelector("#software-keyboard-input")?.value === "exit");
  const input = tab.locator("#software-keyboard-input");
  await input.fill("Exit ");
  await input.press("Enter");
  await tab.waitForFunction(() => /close this tab/i.test(window.lastNotice));
  assert.equal(tab.isClosed(), false);
  console.log("Quit closed the popup, and Exit respected the browser's tab-close restriction.");
} finally {
  await browser?.close();
  server.kill();
}
