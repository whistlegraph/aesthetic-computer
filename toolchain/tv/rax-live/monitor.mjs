// A disposable, local operator window. No session cookies, chat logs or ports on the VPS.
import { chromium } from "playwright-core";
import { spawn } from "node:child_process";
import { randomBytes } from "node:crypto";
import { once } from "node:events";
import { createServer } from "node:http";
import assert from "node:assert/strict";

const mode = process.argv[2],
  verify = mode === "verify";
if (!["watch", "chat", "verify"].includes(mode))
  throw Error("Choose watch, chat or verify");
const token = "/" + randomBytes(24).toString("hex");
let feed,
  browser,
  socket,
  timer,
  closed = false;
const server = createServer((req, res) => {
  if (
    req.url !== token ||
    req.method !== "GET" ||
    feed ||
    req.headers.host !== address
  ) {
    res.writeHead(404).end();
    return;
  }
  feed = spawn(
    "ssh",
    [
      "-T",
      "-o",
      "BatchMode=yes",
      "-o",
      "ConnectTimeout=8",
      "jasellite",
      "cd ~/rax-live/toolchain/tv/rax-live && timeout 7200 ./run watch",
    ],
    { stdio: ["ignore", "pipe", "inherit"] },
  );
  res.writeHead(200, {
    "Content-Type": "video/webm",
    "Cache-Control": "no-store",
    "Accept-Ranges": "none",
  });
  feed.stdout.pipe(res);
  res.on("close", () => feed.kill());
});
server.listen(0, "127.0.0.1");
await once(server, "listening");
const address = "127.0.0.1:" + server.address().port;
async function shutdown() {
  if (closed) return;
  closed = true;
  clearTimeout(timer);
  socket?.close();
  feed?.kill();
  server.closeAllConnections();
  server.close();
  await browser?.close();
}
process.once("SIGTERM", shutdown);
process.once("SIGINT", shutdown);

try {
  browser = await chromium.launch({
    channel: "chrome",
    headless: verify,
    ignoreDefaultArgs: ["--enable-automation"],
    args: [
      "--window-size=430,800",
      "--window-position=30,60",
      "--autoplay-policy=no-user-gesture-required",
    ],
  });
  const page = await browser.newPage({ viewport: null });
  page.once("close", shutdown);
  await page.setContent(`<!doctype html><meta charset=utf-8><title>Rax · Private monitor</title>
    <style>
    body{background:#101116;margin:0;display:grid;place-items:center;height:100dvh}
    main{height:min(100dvh,177.778vw);aspect-ratio:9/16;position:relative}
    video{width:100%;height:100%;display:block}
    output{position:absolute;bottom:12%;left:5%;max-width:84%;overflow-wrap:anywhere;background:#101116de;color:white;font:600 18px/1.35 system-ui;padding:8px 11px;border-radius:12px}
    output:empty{display:none}
    </style><main><video muted autoplay playsinline></video><output></output></main>`);
  await page.evaluate(
    (url) => {
      const video = document.querySelector("video"),
        caption = document.querySelector("output");
      let expiry;
      window.showComment = (text) => {
        text = text
          .replace(
            /[\u0000-\u001f\u007f-\u009f\u202a-\u202e\u2066-\u2069]/gu,
            " ",
          )
          .trim();
        if (!text) return;
        caption.textContent = Array.from(text).slice(0, 140).join("");
        clearTimeout(expiry);
        expiry = setTimeout(() => (caption.textContent = ""), 8000);
      };
      document.onpaste = (e) => {
        e.preventDefault();
        window.showComment(e.clipboardData.getData("text/plain"));
      };
      video.onended = video.onerror = () => {
        video.hidden = true;
        document.title = "Rax · Feed ended";
        caption.textContent = "Feed ended";
      };
      video.src = url;
    },
    "http://" + address + token,
  );

  // Only comment text reaches the private window, never the publisher or agent.
  let next = 0;
  async function receive(raw) {
    if (typeof raw !== "string" || raw.length > 65536 || Date.now() < next)
      return;
    let msg;
    try {
      msg = JSON.parse(raw);
    } catch {
      return;
    }
    if (msg?.event !== "chat" || typeof msg.data?.comment !== "string") return;
    next = Date.now() + 3000;
    await page
      .evaluate((text) => window.showComment(text), msg.data.comment)
      .catch(() => {});
  }
  function connect() {
    if (closed) return;
    socket = new WebSocket("ws://127.0.0.1:21213/");
    socket.onmessage = (e) => receive(e.data);
    socket.onclose = () => {
      if (!closed) timer = setTimeout(connect, 5000);
    };
    socket.onerror = () => socket.close();
    socket.onopen = () => console.error("TikFinity connected locally");
  }
  if (mode === "chat") connect();
  await page.waitForFunction(
    () => document.querySelector("video").currentTime > 1,
    null,
    { timeout: 30000 },
  );
  console.error("Private Rax video playing");
  if (verify) {
    const caption = page.locator("output");
    await receive("bad JSON");
    await receive(
      JSON.stringify({ event: "gift", data: { comment: "hidden" } }),
    );
    assert.equal(await caption.textContent(), "");
    await receive(
      JSON.stringify({
        event: "chat",
        data: { comment: "<img src=x> hello\u202e!" },
      }),
    );
    assert.equal(await caption.textContent(), "<img src=x> hello !");
    assert.equal(await page.locator("img").count(), 0);
    await receive(
      JSON.stringify({ event: "chat", data: { comment: "too soon" } }),
    );
    assert.equal(await caption.textContent(), "<img src=x> hello !");
    await page.waitForFunction(
      () => !document.querySelector("output").textContent,
      null,
      { timeout: 12000 },
    );
    assert.ok(
      await page.evaluate(
        () => document.querySelector("video").currentTime > 5,
      ),
    );
    console.error("Comment filtering, rate limit and expiry passed");
  } else {
    await Promise.race([once(page, "close"), once(browser, "disconnected")]);
  }
} finally {
  await shutdown();
}
