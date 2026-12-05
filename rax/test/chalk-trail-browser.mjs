// Capture a drag faster than the rider can run, then observe the normal room input.
import assert from "node:assert/strict";
import { once } from "node:events";
import { readFile } from "node:fs/promises";
import { chromium } from "playwright";
import { createRaxServer } from "../server.mjs";
import { STAGE } from "../world.mjs";

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, "127.0.0.1");
  await once(app.server, "listening");
  browser = await chromium.launch({ channel: "chrome", headless: true });
  const page = await browser.newPage({
    viewport: { width: 1024, height: 650 },
  });
  page.setDefaultTimeout(12000);
  page.on("pageerror", (error) => console.error(error.message));
  const source = await readFile(
    new URL("../client.mjs", import.meta.url),
    "utf8",
  );
  await page.route("**/client.mjs*", (route) =>
    route.fulfill({
      contentType: "text/javascript",
      body:
        source +
        "\nwindow.sampleChalkSurface = (x,y) => chalkSurface({x,y},true)?.at;",
    }),
  );
  await page.addInitScript(() => localStorage.setItem("rax-boom", "11"));
  await page.goto("http://127.0.0.1:" + app.server.address().port + "/?debug");
  await page.waitForFunction(
    () => window.sampleChalkSurface && window.raxDebug?.().seat >= 0,
  );
  const seat = await page.evaluate(() => raxDebug().seat),
    match = app.rooms.get(STAGE).match;
  const stick = [...match.items.values()].find((i) => i.kind === "chalk");
  stick.holder = seat;
  const p = match.seats[seat].player;
  Object.assign(p, {
    x: 0,
    z: 1.5,
    y: 1.7,
    vx: 0,
    vy: 0,
    vz: 0,
    onGround: true,
  });
  p.life++;
  await page.waitForFunction(
    () => raxDebug().holding && Math.abs(raxDebug().player.x) < 0.2,
  );
  if (!(await page.evaluate(() => raxDebug().third)))
    await page.keyboard.press("v");
  if (!(await page.evaluate(() => raxDebug().freeCursor)))
    await page.keyboard.press("Escape");
  await page.mouse.move(400, 250);

  await page.evaluate(() => raxLook({ yaw: 0, pitch: -50 }));
  await page.waitForFunction(
    () =>
      raxDebug().third && raxDebug().freeCursor && raxDebug().boomLength > 7,
  );
  await page.waitForTimeout(350);
  const stroke = await page.evaluate(() => {
    const p = raxDebug().player,
      choices = [];
    for (let y = 95; y <= 550; y += 22) {
      const points = [];
      for (let x = 100; x <= 900; x += 18) {
        const at = sampleChalkSurface(x, y);
        if (at && Math.hypot(at.x, at.z) < 9.4)
          points.push({ x, y, at, d: Math.hypot(at.x - p.x, at.z - p.z) });
      }
      for (const start of points)
        for (const end of points) {
          const span = Math.hypot(start.at.x - end.at.x, start.at.z - end.at.z);
          if (start.d < 2.8 && end.d > 5.2 && span > 5.5)
            choices.push({ start, end, span });
        }
    }
    return choices.sort((a, b) => b.span - a.span)[0];
  });
  assert(
    stroke,
    "a nearby start and a distant endpoint are visible in the chase camera",
  );
  await page.mouse.move(stroke.start.x, stroke.start.y);
  await page.mouse.down();
  await page.mouse.move(stroke.end.x, stroke.end.y, { steps: 8 });
  await page.mouse.up();
  const began = Date.now();
  while (Date.now() - began < 7000) {
    const last = match.chalk[seat].at(-1)?.at(-1);
    if (
      last &&
      Math.hypot(last.x - stroke.end.at.x, last.z - stroke.end.at.z) < 1
    )
      break;
    await new Promise((r) => setTimeout(r, 40));
  }
  const path = match.chalk[seat].flat(),
    body = match.seats[seat].player;
  assert(path.length > 10);
  assert(
    Math.hypot(path[0].x - path.at(-1).x, path[0].z - path.at(-1).z) > 4.5,
  );
  assert(Math.hypot(body.x - stroke.end.at.x, body.z - stroke.end.at.z) < 2);
  console.log(
    "Released drag drew",
    path.length,
    "server-validated points over",
    stroke.span.toFixed(1),
    "metres.",
  );
} finally {
  await browser?.close();
  await app.close();
}
