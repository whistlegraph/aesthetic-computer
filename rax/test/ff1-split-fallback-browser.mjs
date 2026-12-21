// A split screen's second view shows its picture whether or not its own address answers.
// The FF1's player does not load p2.rax.ac: the view is then drawn on the first view's canvas, under the frame.
//   RAX_SHOT=folder keeps a picture of each.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createServer, connect } from 'node:net';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

async function split(answers) {
  const app = createRaxServer({ guests: true });
  await app.ready;
  // (Two ports side by side, so not the system's own pick: that hands neighbours to the other case.)
  app.server.listen(20000 + 2 * Math.floor(Math.random() * 10000), '127.0.0.1');
  await once(app.server, 'listening');
  const { port } = app.server.address(), sockets = new Set();
  // The second view's address is the next port: the same server, or one that hangs up.
  const next = createServer((from) => {
    sockets.add(from); from.on('error', () => {}).on('close', () => sockets.delete(from));
    if (!answers) return from.destroy();
    const to = connect(port, '127.0.0.1').on('error', () => from.destroy());
    from.on('close', () => to.destroy()); from.pipe(to).pipe(from);
  });
  next.listen(port + 1, '127.0.0.1');
  await once(next, 'listening');
  const browser = await chromium.launch({ ...(process.env.RAX_CHROME_CHANNEL ? { channel: process.env.RAX_CHROME_CHANNEL } : {}) });
  try {
    const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
    await page.addInitScript(() => {
      const pad = (index) => ({ connected: true, id: 'Xbox Wireless Controller', index, mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) });
      window.pads = [pad(0)];
      window.addPad = () => { window.pads[1] = pad(1); };
      Object.defineProperty(navigator, 'getGamepads', { value: () => window.pads });
    });
    await page.goto(`http://127.0.0.1:${port}/?console=ff1&views=apart`);
    await page.waitForFunction(() => window.rax?.state().connected);
    const at = Date.now();
    await page.evaluate(() => window.addPad());
    const frame = page.locator(answers ? 'iframe[data-rax-apart]' : 'iframe[data-rax-second-pad]:not([data-rax-apart])');
    await frame.waitFor({ state: 'attached', timeout: 9000 }); // (well inside the twelve seconds a silent address is given)
    const wait = Date.now() - at;
    const view = await (await frame.elementHandle()).contentFrame();
    await view.waitForFunction(() => window.rax?.state().connected && document.querySelector('#game')?.raxStats?.backend, null, { timeout: 25000 });
    await page.waitForTimeout(4500); // (an address that answered must still be the one in use after the short wait)
    assert.equal(await frame.count(), 1);
    const covers = await frame.evaluate(f => getComputedStyle(f).backgroundColor);
    if (!answers) {
      assert.equal(covers, 'rgba(0, 0, 0, 0)', 'nothing may cover the picture drawn under the frame');
      assert.equal(await frame.evaluate(f => getComputedStyle(f).colorScheme), 'normal');
    }
    const backend = await view.evaluate(() => document.querySelector('#game').raxStats.backend);
    if (process.env.RAX_SHOT) await page.screenshot({ path: `${process.env.RAX_SHOT}/split-${answers ? 'apart' : 'fallback'}.png` });
    return { answers, wait, covers, backend };
  } finally {
    await browser.close();
    for (const s of sockets) s.destroy();
    next.close();
    await app.close();
  }
}
console.log(await Promise.all([split(false), split(true)]));
console.log('FF1 split fallback passed.');
