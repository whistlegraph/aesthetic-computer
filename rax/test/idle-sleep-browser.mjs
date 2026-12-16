// 🌙 The room under an up prompt sleeps when nobody moves, wakes on a pointer
// over the prompt, and never sleeps once the paper is down (idle-sleep.mjs).
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const app = createRaxServer({ guests: true, prefix: '/rax' });
await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const base = `http://127.0.0.1:${app.server.address().port}`;
const browser = await chromium.launch({ channel: 'chrome', headless: true });
try {
  const page = await browser.newPage({ viewport: { width: 640, height: 480 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  if (process.env.DEBUG) { page.on('console', m => console.log('console:', m.text().slice(0, 200))); page.on('requestfailed', r => console.log('failed:', r.url())); page.on('response', r => r.status() >= 400 && console.log(r.status(), r.url())); }
  const sheet = await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-sheet.mjs', import.meta.url), 'utf8');
  await page.route('**/sheet.mjs', route => route.fulfill({ contentType: 'text/javascript', body: sheet }));
  const corner = await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-corner.mjs', import.meta.url), 'utf8');
  await page.route('**/rax/rax-corner.mjs', route => route.fulfill({ contentType: 'text/javascript', body: corner }));
  await page.route('**/host', route => route.fulfill({ contentType: 'text/html', body: `<!doctype html>
    <div id="aesthetic-computer" style="position:fixed;inset:0">prompt</div><script type="module">
    import {raxSheet} from '/rax/sheet.mjs';
    window.acPAUSE=()=>{};window.acRESUME=()=>{};
    window.hello=0;window.drew=0;
    addEventListener('message', e=>{if(e.data?.type==='rax:sheet:hello')window.hello++;if(e.data?.type==='rax:sheet:drew')window.drew++});
    window.sheet=raxSheet;
    raxSheet({action:'warm'});
    </script>` }));
  await page.goto(base + '/host');
  await page.waitForFunction(() => window.hello >= 1, {}, { timeout: 20000 });
  const frame = page.frames().find(f => f.url().includes('embed=prompt'));
  // The view writes canvas.raxStats anew on each draw: a draw is a new object.
  await frame.evaluate(() => {
    const canvas = document.querySelector('canvas'); let seen = null; window.draws = 0;
    const tick = () => { if (canvas.raxStats !== seen) { seen = canvas.raxStats; window.draws++; } requestAnimationFrame(tick); };
    requestAnimationFrame(tick);
  });
  const draws = async (ms) => { const a = await frame.evaluate(() => draws); await page.waitForTimeout(ms); return (await frame.evaluate(() => draws)) - a; };
  await page.mouse.move(100, 100); await page.mouse.move(120, 130); // (the page took its time to load: stir it)
  assert.ok(await draws(1000) >= 2, 'the room turns while someone is there');
  await frame.waitForFunction(() => window.raxSleep.slept, {}, { timeout: 15000 });
  await page.waitForTimeout(200);
  assert.equal(await draws(1500), 0, 'asleep, the room draws nothing');
  const drewBefore = await page.evaluate(() => drew);
  await page.waitForTimeout(2200);
  assert.ok(await page.evaluate(n => drew > n, drewBefore), 'the host still hears the room is there');
  await page.mouse.move(200, 200); await page.mouse.move(260, 240);
  await frame.waitForFunction(() => !window.raxSleep.slept, {}, { timeout: 2000 });
  assert.ok(await draws(1000) >= 2, 'a pointer over the prompt wakes the room');
  await frame.waitForFunction(() => window.raxSleep.slept, {}, { timeout: 15000 });
  await page.keyboard.type('hello');
  await page.waitForTimeout(300);
  assert.equal(await frame.evaluate(() => window.raxSleep.slept), true, 'typing in the prompt leaves it asleep');
  // The paper drops: the world is in use and stays awake.
  await page.evaluate(() => sheet({ action: 'show' }));
  await frame.waitForFunction(() => !window.raxSleep.slept, {}, { timeout: 5000 });
  await page.waitForTimeout(6000);
  assert.equal(await frame.evaluate(() => window.raxSleep.slept), false, 'an open world never sleeps');
  assert.ok(await draws(1000) >= 2, 'and keeps drawing');
  // In a desktop split, keyboard focus may belong to another app even
  // though the entire prompt is visible. Test both the preview and Esc.
  await page.addInitScript(() => { if (window === top) window.acElectron = { isElectron:true }; });
  await page.goto(base + '/host');
  await page.waitForFunction(() => window.hello >= 1);
  const embedded = page.frames().find(f => f.url().includes('embed=prompt'));
  const checkApp = async () => {
    await page.evaluate(() => acRaxSheet.windowFocus(false));
    await embedded.waitForFunction(() => raxWatch().resting && !raxWatch().hidden && !raxWatch().sheetOpen);
    const pace = await embedded.evaluate(async () => {
      const game = document.querySelector('#game'), start = performance.now();
      let seen = game.raxStats, ticks = 0, frames = 0;
      do {
        await new Promise(requestAnimationFrame);
        ticks++;
        if (seen !== game.raxStats) { frames++; seen = game.raxStats; }
      } while (performance.now() - start < 1200);
      return { ticks, frames, ms:performance.now()-start, slept:raxSleep.slept };
    });
    assert.equal(pace.slept,false);
    assert.ok(pace.frames >= .8*Math.min(pace.ticks,pace.ms*.06),JSON.stringify(pace));
  };
  await page.waitForTimeout(5000);
  await checkApp();
  await page.evaluate(() => sheet({ action:'show' }));
  await embedded.waitForFunction(() => raxWatch().sheetShown);
  await page.evaluate(() => sheet({ action:'hide' }));
  await page.waitForFunction(() => !acRaxSheet.up);
  await checkApp();
  await page.evaluate(() => acRaxSheet.offstage(true));
  await embedded.waitForFunction(() => raxWatch().away, null, {polling:100});
  await embedded.evaluate(() => { window.lastPicture = document.querySelector('#game').raxStats; });
  await page.waitForTimeout(350);
  assert.ok(await embedded.evaluate(() => lastPicture === document.querySelector('#game').raxStats));
  assert.deepEqual(errors, []);
  console.log('idle sleep browser ok');
} finally {
  await browser.close();
  app.server.closeAllConnections?.(); app.server.close();
  setTimeout(() => process.exit(process.exitCode || 0), 200);
}
