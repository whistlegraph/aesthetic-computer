// The FF1 artwork player embeds Rax across origins and can restrict gamepad input.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createServer } from 'node:http';
import { mkdtemp, rm } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-ff1-test-'));
const app = createRaxServer({ stateDir: dir });
await app.ready;
const player = createServer((_req, res) => {
  res.setHeader('Content-Type', 'text/html');
  res.setHeader('Permissions-Policy', 'gamepad=()');
  res.end(`<iframe sandbox="allow-scripts allow-same-origin" src="http://127.0.0.1:${app.server.address().port}/"></iframe>`);
});
let browser;
try {
  for (const server of [app.server, player]) {
    server.listen(0, '127.0.0.1');
    await once(server, 'listening');
  }
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: [`--host-resolver-rules=MAP 127.0.0.1:8080 127.0.0.1:${player.address().port}`],
  });
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(() => {
    localStorage.setItem('ac:fps-hud', '1');
    window.EventSource = class extends EventTarget {
      constructor(url) {
        super();
        if (url.endsWith('/mic/events')) setTimeout(() => {
          this.onmessage?.({data: '4'});
          this.dispatchEvent(new MessageEvent('caption', {data: JSON.stringify({text: 'checking the microphone'})}));
        }, 100);
      }
    };
  });
  await page.goto('http://127.0.0.1:8080/');
  const artwork = page.frames().find(frame => frame.parentFrame());
  const blocked = await artwork.evaluate(() => {
    try { navigator.getGamepads(); } catch (error) { return error.name; }
  });
  assert.equal(blocked, 'SecurityError');
  await artwork.waitForFunction(() => window.rax?.state().connected && document.querySelector('#game')?.raxStats?.backend);
  await artwork.waitForFunction(() => document.querySelector('#game')?.raxStats?.hudRegions?.some(r => r.id === 'mic caption'));
  assert.deepEqual(errors, []);
  console.log('Cross-origin Rax connects and draws with gamepads blocked.');
} finally {
  await browser?.close();
  player.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
