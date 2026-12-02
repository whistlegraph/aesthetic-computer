// node rax/test/sheet-transition-browser.mjs <replay.html> [prompt-url] [--worktree] [--webkit]
import assert from 'node:assert/strict';
import { writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { chromium, webkit } from 'playwright';
import sharp from 'sharp';

const [output, address = 'https://aesthetic.computer/'] = process.argv.slice(2).filter(arg => !['--worktree', '--webkit'].includes(arg));
if (!output) throw new Error('Provide a destination for the HTML replay');
const url = new URL(address);
url.searchParams.set('ac-automation', '1');
const safari = process.argv.includes('--webkit');
const browser = safari ? await webkit.launch() : await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  const page = await browser.newPage({ viewport: { width: 640, height: 448 }, serviceWorkers: 'block' });
  await page.addInitScript(() => { window.acAutomation = true; });
  const overlays = new Set();
  if (process.argv.includes('--worktree')) {
    const files = new Map([
      ['/aesthetic.computer/bios.mjs', '../../system/public/aesthetic.computer/bios.mjs'],
      ['/aesthetic.computer/disks/prompt.mjs', '../../system/public/aesthetic.computer/disks/prompt.mjs'],
      ['/aesthetic.computer/lib/rax-sheet.mjs', '../../system/public/aesthetic.computer/lib/rax-sheet.mjs'],
      ...['view', 'client', 'wrist', 'gait', 'sfx', 'lens-host', 'project'].map(name => ['/rax/' + name + '.mjs', '../' + name + '.mjs']),
    ]);
    await page.context().route(u => u.origin === url.origin && files.has(u.pathname), route => {
      const path = new URL(route.request().url()).pathname;
      overlays.add(path);
      return route.fulfill({ contentType: 'text/javascript', path: fileURLToPath(new URL(files.get(path), import.meta.url)) });
    });
  }
  // Use the same daylight for the sandy terrain in every capture.
  await page.clock.install({ time: new Date('2026-11-30T20:00:00Z') });
  await page.goto(url.href, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => {
    const guest = document.querySelector('iframe[title="rax"]');
    return window.acFrameGrid && guest?.contentDocument?.querySelector('canvas')?.raxStats &&
      !document.querySelector('canvas[title="rax is loading"]');
  }, null, { timeout: 90000 });
  if (process.argv.includes('--worktree')) assert.equal(overlays.size, 10, 'all worktree modules must load');
  const grid = await page.evaluate(() => window.acFrameGrid);
  const x = grid.left + (grid.width - 22) * grid.pixel;
  const y = grid.top + (grid.height - 22) * grid.pixel;
  await page.mouse.move(x, y);
  await page.clock.pauseAt(new Date(await page.evaluate(() => Date.now() + 1500)));
  const cdp = safari ? null : await page.context().newCDPSession(page);
  const frames = [];
  const sample = async ms => {
    const state = await page.evaluate(() => {
      const guest = document.querySelector('iframe[title="rax"]');
      const paper = document.getElementById('aesthetic-computer');
      const opacity = Number(getComputedStyle(paper).opacity);
      if (opacity > 0 && opacity < 1) {
        const cursor = document.querySelector('#rax-sheet-reticle');
        if (!cursor || cursor !== window.entryReticle || cursor.hidden || getComputedStyle(cursor).opacity !== '1')
          throw Error('the sheet lost its original reticle during flight');
      }
      const grid = window.acFrameGrid, weight = window.acRaxSheet.cornerWeight;
      const center = [innerWidth / 2 + weight * (grid.left + (grid.width - 22) * grid.pixel - innerWidth / 2),
        innerHeight / 2 + weight * (grid.top + (grid.height - 22) * grid.pixel - innerHeight / 2)];
      return { opacity, center, open: guest.style.pointerEvents === 'auto' };
    });
    const data = cdp ? (await cdp.send('Page.captureScreenshot', { format: 'jpeg', quality: 86, fromSurface: true })).data
      : (await page.screenshot({ type: 'jpeg', quality: 86 })).toString('base64');
    frames.push({ ms, ...state, data });
  };
  await page.evaluate(() => { window.entryReticle = document.getElementById('rax-sheet-reticle'); });
  await sample(0);
  await page.evaluate(() => {
    window.transitionInputFocus = 0;
    addEventListener('focusin', event => {
      if (event.target.matches('input,textarea')) window.transitionInputFocus++;
    });
  });
  await page.mouse.click(x, y);
  for (let ms = 16; ms <= 1760; ms += 16) {
    await page.clock.runFor(16);
    await sample(ms);
  }
  assert.ok(frames[0].opacity > 0.99 && frames.at(-1).open && frames.at(-1).opacity === 0, 'clicking the folded corner must open Rax');
  for (let i = 1; i < frames.length; i++) assert.ok(frames[i].opacity <= frames[i - 1].opacity, 'paper reappeared during entry');
  assert.equal(await page.evaluate(() => window.transitionInputFocus), 0, 'clicking the fold opened the Prompt editor');
  await page.evaluate(() => history.back());
  const exitStart = frames.length;
  for (let i = 1; i <= 60; i++) {
    await page.clock.runFor(16);
    await sample(1760 + i * 16);
  }
  await writeFile(resolve(output), viewer(frames));
  const parkedPixels = await terrainPixels(frames[0]);
  assert.ok(parkedPixels > 100, 'the parked globe must be visible');
  for (const [index, frame] of frames.entries()) {
    assert.ok(await terrainPixels(frame) >= 45, `globe disappeared on frame ${index + 1} at ${frame.ms} ms`);
  }
  for (let i = exitStart; i < frames.length; i++) assert.ok(frames[i].opacity >= frames[i - 1].opacity, 'paper vanished during exit');
  assert.equal(await page.evaluate(() => window.acRaxSheet.up), false, 'Back restores Prompt');
  await page.mouse.click(90, 120);
  await page.clock.runFor(160);
  assert.ok(await page.evaluate(() => window.transitionInputFocus > 0), 'a tap on the paper still opens the editor');
  console.log(`${frames.length} frames at 16 ms intervals · ${resolve(output)}`);
} finally { await browser.close(); }

// Sample the roof under the traveling reticle, including its paler color through the paper.
async function terrainPixels(frame) {
  const { data, info } = await sharp(Buffer.from(frame.data, 'base64')).removeAlpha().raw().toBuffer({ resolveWithObject: true });
  let count = 0;
  const [cx, cy] = frame.center.map(Math.round);
  for (let y = Math.max(0, cy - 24); y < Math.min(info.height, cy + 25); y++) {
    for (let x = Math.max(0, cx - 24); x < Math.min(info.width, cx + 25); x++) {
      const i = (y * info.width + x) * info.channels;
      const r = data[i], g = data[i + 1], b = data[i + 2];
      const sand = r - b > 13 && g - b > 5 && r > g - 4;
      const grass = g - r > 6 && g - b > 5 && r > b - 24;
      if ((sand || grass) && r > 90 && r < 245) count++;
    }
  }
  return count;
}

function viewer(frames) {
  return `<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>Prompt → Rax → Prompt</title><style>
*{box-sizing:border-box}body{margin:auto;background:#111318;color:#f7f5ee;font:16px system-ui;max-width:1000px;padding:16px}img{display:block;width:100%;max-height:78vh;object-fit:contain;image-rendering:pixelated}
nav{display:flex;align-items:center;gap:8px;flex-wrap:wrap;margin:12px 0}button{font:inherit;color:inherit;background:#282c35;border:1px solid #545a66;border-radius:4px;padding:6px 12px}button:focus-visible,input:focus-visible{outline:2px solid #ffe18a}input{flex:1;min-width:90px}output{font-variant-numeric:tabular-nums}
</style><img id="shot" alt="Captured browser frame of the round trip between Prompt and Rax"><nav aria-label="Replay controls">
<button id="prev" aria-label="Previous frame">←</button><button id="play">Play</button><button id="next" aria-label="Next frame">→</button>
<input id="seek" type="range" aria-label="Frame" min="0" max="${frames.length-1}" value="0"><output id="label"></output></nav>
<script>
const frames = ${JSON.stringify(frames)};
const el = id => document.getElementById(id);
let index = 0, timer;
function draw(n) {
  index = Math.max(0, Math.min(frames.length - 1, n));
  const frame = frames[index];
  el('shot').src = 'data:image/jpeg;base64,' + frame.data;
  el('seek').value = index;
  el('label').textContent = 'Frame ' + (index + 1) + ' / ' + frames.length +
    ' · ' + frame.ms + ' ms · paper ' + Math.round(100 * frame.opacity) + '%';
}
function stop() {
  clearInterval(timer);
  timer = null;
  el('play').textContent = 'Play';
}
function step(to) {
  stop();
  draw(to);
}
el('seek').oninput = event => step(Number(event.target.value));
el('prev').onclick = () => step(index - 1);
el('next').onclick = () => step(index + 1);
el('play').onclick = () => {
  if (timer) return stop();
  if (index === frames.length - 1) draw(0);
  el('play').textContent = 'Pause';
  timer = setInterval(() => {
    draw(index + 1);
    if (index === frames.length - 1) stop();
  }, 16);
};
onkeydown = event => {
  if (event.key !== 'ArrowLeft' && event.key !== 'ArrowRight') return;
  event.preventDefault();
  step(index + (event.key === 'ArrowRight' ? 1 : -1));
};
draw(0);
</script></html>`;
}
