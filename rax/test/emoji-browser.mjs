// node rax/test/emoji-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { revision } from '../../system/public/aesthetic.computer/disks/common/emoji-atlas/data.mjs';

const mirror = await readFile(new URL(
  '../../system/public/aesthetic.computer/disks/common/emoji-atlas/atlas-' + revision + '.bin', import.meta.url));
const blockBytes = 64 * 192;
const dir = await mkdtemp(join(tmpdir(), 'rax-emoji-'));
const app = createRaxServer({ guests: true, stateDir: dir });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const origin = 'http://127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
try {
  let firstFrame;
  for (const outage of [false, true]) {
    const context = await browser.newContext();
    const page = await context.newPage();
    let blocks = 0, mirrors = 0;
    page.on('request', req => {
      if (req.url().endsWith('/atlas-' + revision + '.bin')) mirrors++;
    });
    await page.route('https://assets.aesthetic.computer/type/emoji-18-' + revision + '/*.bin', async route => {
      blocks++;
      if (outage) return route.abort();
      const index = Number(new URL(route.request().url()).pathname.split('/').pop().split('.')[0]);
      return route.fulfill({ body: mirror.subarray(index * blockBytes, (index + 1) * blockBytes),
        contentType: 'application/octet-stream', headers: { 'Access-Control-Allow-Origin': '*' } });
    });
    await page.route(origin + '/', route => route.fulfill({contentType: 'text/html', body: '<title>Wall test</title>'}));
    await page.goto(origin);
    const draw = source => page.evaluate(async code => {
      const { kidlispWall } = await import('/kidlisp-wall.mjs');
      const wall = await kidlispWall('test', { width: 64, height: 40, logical: 64, source: code });
      return Array.from(wall.step());
    }, source);
    await draw('; 😀\n(wipe cyan)');
    assert.equal(blocks, 0);
    assert.equal(mirrors, 0);
    const source = '(wipe black)\n(write "💙" 0 0)';
    const [a, b] = await Promise.all([draw(source), draw(source)]);
    assert.deepEqual(a, b);
    assert.ok(a.some((v, i) => i % 4 === 2 && v > 100 && v > a[i - 2] + 30));
    if (outage) assert.deepEqual(a, firstFrame);
    else firstFrame = a;
    const wrapped = await draw('(wipe black)\n(write "💙💙💙" 0 0 "transparent" 1 14)');
    assert.ok(wrapped.some((v, i) => i > 64 * 15 * 4 && i % 4 === 2 && v > 100 && v > wrapped[i - 2] + 30));
    assert.equal(blocks, 1);
    assert.equal(mirrors, outage ? 1 : 0);
    await context.close();
  }
  console.log('Emoji walls render on frame one, share blocks and recover from an asset outage.');
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
process.exit(0);
