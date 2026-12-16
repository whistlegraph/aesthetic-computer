import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, prefix: '/rax', verifyIdentity: async handle => ({ handle, sub: 'account:' + handle }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch({
  ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
  args: process.env.RAX_GPU ? ['--enable-unsafe-webgpu'] : ['--disable-webgl'],
});
try {
  const page = await browser.newPage({ viewport: { width: 480, height: 300 } });
  const errors = [];
  page.setDefaultTimeout(20000);
  page.on('pageerror', error => { errors.push(error.message); console.error(error.message); });
  await page.addInitScript(gpu => {
    if (window !== top && !location.search.includes('embed=prompt')) return;
    localStorage.setItem('ac:fps-hud', '1');
    if (!gpu) Object.defineProperty(navigator, 'gpu', { value: undefined });
    window.acTOKEN = 'density-test';
    if (window === top) window.acElectron = { platform: 'linux', isElectron: true };
  }, !!process.env.RAX_GPU);
  const check = (frame, width, visible = true) => frame.waitForFunction(([width, visible]) => {
    const stats = document.querySelector('#game')?.raxStats;
    return stats?.grid.width === width && stats.hudRegions?.some(r => r.id === 'density') === visible;
  }, [width, visible]);
  const zoom = async frame => {
    await frame.waitForFunction(() => window.raxDebug?.().alive && window.raxDebug().sheetOpen && window.raxDebug().orbitMix === 0 && document.hasFocus());
    console.log('Renderer', await frame.evaluate(() => document.querySelector('#game').raxStats.backend));
    await page.keyboard.down('w');
    await page.keyboard.down('Control');
    await page.keyboard.down('Shift');
    assert.deepEqual(await frame.evaluate(() => raxDebug().heldControls), ['KeyW']);
    await page.keyboard.press('Equal');
    await page.keyboard.up('Shift');
    await check(frame, 160);
    assert.deepEqual(await frame.evaluate(() => raxDebug().heldControls), ['KeyW']);
    await page.keyboard.up('w');
    await page.keyboard.press('Minus');
    await check(frame, 240);
    await page.keyboard.press('Minus');
    await check(frame, 480);
    await page.keyboard.press('0');
    await page.keyboard.up('Control');
    await check(frame, 240);
    await check(frame, 240, false);
    await page.keyboard.press('Control+0');
    await check(frame, 240);
    await page.keyboard.down('c');
    assert.deepEqual(await frame.evaluate(() => raxDebug().heldControls), ['KeyC']);
    await page.keyboard.up('c');
  };
  await page.goto(base + '/rax/?debug&smooth=0');
  await check(page, 240, false);
  await zoom(page);
  await page.evaluate(() => window.acChangeDensity(1));
  await check(page, 160);
  await page.evaluate(() => window.acChangeDensity(0));
  await check(page, 240);
  if (process.env.AC_SHOT_DIR) await page.screenshot({ path: process.env.AC_SHOT_DIR + '/rax-density.png', clip: { x: 0, y: 0, width: 480, height: 110 } });
  // The prompt over the app's game is drawn at the game's density, not its own (2026-12-14, @jeffrey: "keep it"): it loads at it, follows it, and says its own change back.
  await page.route(new RegExp('^' + base + '/prompt:noglaze(\\?.*)?$'), route => route.fulfill({ contentType: 'text/html', body: `
    <script>
      let density = Number(new URLSearchParams(location.search).get('density')) || 1;
      window.loadedAt = density; window.words = [];
      const laid = d => ({ pixel: d, left: 0, top: 0, width: 480 / d, height: 300 / d, density: d });
      window.sheet = (action, d) => parent.postMessage({ type: 'rax:prompt', action, value: action === 'show' ? null : action === 'density' ? d : laid(d ?? density) }, location.origin);
      window.change = d => { density = d; sheet('density', d); sheet('grid'); };
      addEventListener('message', e => {
        if (e.data?.type !== 'rax:paper') return;
        words.push(e.data.density);
        if (e.data.density > 0 && e.data.density !== density) { density = e.data.density; sheet('grid'); }
      });
      sheet('ready');
    </script>` }));
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.querySelector('iframe[name=rax-prompt]'));
  await page.waitForFunction(() => window.frames['rax-prompt']?.location.href.includes('/prompt'));
  const prompt = page.frame({ name: 'rax-prompt' });
  await prompt.waitForFunction(() => window.words?.length > 0);
  assert.equal(await prompt.evaluate(() => loadedAt), 2, 'the prompt loads at the app\'s density');
  await check(page, 240, false);
  await prompt.evaluate(() => sheet('grid', 3)); // (a grid at another density is stale)
  await page.waitForTimeout(200);
  await check(page, 240, false);
  await prompt.evaluate(() => change(3)); // ⌘+ on the prompt
  await check(page, 160);
  await prompt.evaluate(() => sheet('show'));
  await check(page, 160);
  assert.equal(await page.evaluate(() => sessionStorage.getItem('ac-density')), '3', 'the app keeps the prompt\'s change');
  await page.evaluate(() => window.acChangeDensity(0));
  await check(page, 240);
  await prompt.waitForFunction(() => words.at(-1) === 2);
  console.log('Standalone Linux zoom, reset, HUD and View menu passed');

  // The prompt owns the grid and replies only when its pixel size changes.
  await page.route(base + '/host', route => route.fulfill({ contentType: 'text/html', body: `
    <style>body { margin:0 } iframe { width:100%; height:100vh; border:0; display:block }</style>
    <script>
      window.steps = [];
      let pixel = 2;
      function grid() {
        frames[0].postMessage({type:'rax:sheet', open:true, phase:'opened',
          grid:{pixel, left:0, top:0, width:480/pixel, height:300/pixel}}, location.origin);
      }
      onmessage = ({data}) => {
        if (data.type === 'rax:sheet:hello') grid();
        if (data.type !== 'rax:sheet:density') return;
        steps.push(data.step);
        const next = data.step ? pixel + data.step : 2;
        if (pixel !== next) { pixel = next; grid(); }
      };
    </script>
    <iframe src="/rax/?debug&embed=prompt&smooth=0"></iframe>` }));
  await page.goto(base + '/host');
  const frame = page.frames().find(f => f.url().includes('embed=prompt'));
  await check(frame, 240, false);
  await frame.locator('#game').focus();
  await zoom(frame);
  assert.deepEqual(await page.evaluate(() => steps), [1, -1, -1, 0, 0]);
  await check(frame, 240, false);
  // Slab retiles the live game while the prompt is paused. No new grid
  // arrives until the prompt wakes or the player changes density.
  const margins = () => frame.evaluate(() => {
    const { grid, hudInset, hudRegions } = document.querySelector('#game').raxStats;
    const portrait = hudRegions.find(r => r.id === 'portrait');
    return { right: hudInset.x, bottom: grid.height - portrait.y - portrait.h };
  });
  const initial = await margins();
  for (const [width, height] of [[702, 388], [465, 388], [465, 267], [480, 300]]) {
    await page.setViewportSize({ width, height });
    await frame.waitForFunction(([cols, rows]) => {
      const grid = document.querySelector('#game').raxStats.grid;
      return grid.width === cols && grid.height === rows;
    }, [Math.ceil(width / 2), Math.ceil(height / 2)]);
    assert.deepEqual(await margins(), initial, `HUD follows the ${width} × ${height} tile`);
  }
  await page.evaluate(() => { pixel = 3; grid(); });
  await check(frame, 160);
  assert.deepEqual(errors, []);
  console.log('Embedded zoom, reset, HUD, duck and movement passed');

  // 🔬 One density for rax standing alone and the prompt over it (2026-12-14,
  // @jeffrey: "make sure our prompt and rax dpy / density never goes out of
  // sync with one another!"): a browser, as the FF1 is, not the app.
  const own = await browser.newPage({ viewport: { width: 480, height: 300 } });
  own.setDefaultTimeout(20000);
  const ownErrors = [];
  own.on('pageerror', error => { ownErrors.push(error.message); console.error(error.message); });
  await own.addInitScript(gpu => {
    if (!gpu) Object.defineProperty(navigator, 'gpu', { value: undefined });
    window.acTOKEN = 'density-test';
    if (window === top && !sessionStorage.getItem('ac-density')) sessionStorage.setItem('ac-density', '2');
  }, !!process.env.RAX_GPU);
  await own.route(new RegExp('^' + base + '/prompt:noglaze(\\?.*)?$'), route => route.fulfill({ contentType: 'text/html', body: `
    <script>
      let density = Number(new URLSearchParams(location.search).get('density')) || 1;
      window.loadedAt = density; window.words = [];
      const say = (action, value) => parent.postMessage({ type: 'rax:prompt', action, value }, location.origin);
      const laid = d => ({ pixel: d, left: 0, top: 0, width: 480 / d, height: 300 / d, density: d });
      window.change = d => { density = d; say('density', d); say('grid', laid(d)); }; // (bios changeDensity, then the reframe)
      window.stale = d => say('grid', laid(d));
      window.back = () => say('show', null);
      addEventListener('message', e => {
        if (e.source !== parent || e.data?.type !== 'rax:paper') return;
        words.push(e.data.density);
        if (e.data.density > 0 && e.data.density !== density) { density = e.data.density; say('grid', laid(density)); }
      });
      say('ready', laid(density));
    </script>` }));
  const width = w => own.waitForFunction(w => document.querySelector('#game')?.raxStats?.grid.width === w, w);
  const openPrompt = async () => {
    await own.keyboard.press('Escape');
    // The iframe can be visible before its document has loaded after a reload.
    await own.waitForFunction(() => {
      const frame = document.querySelector('iframe[name=rax-prompt]');
      return frame?.style.visibility === 'visible' && frame.contentWindow?.words?.length > 0;
    });
    return own.frame({ name: 'rax-prompt' });
  };
  await own.goto(base + '/rax/?debug&smooth=0');
  await width(240);
  await own.waitForFunction(() => window.raxDebug?.().alive);
  const over = await openPrompt();
  assert.equal(await over.evaluate(() => loadedAt), 2, 'the prompt loads at rax\'s density');
  await width(240);
  await over.evaluate(() => change(3));
  await width(160);
  assert.equal(await own.evaluate(() => sessionStorage.getItem('ac-density')), '3', 'a change on the prompt is kept by rax');
  await over.evaluate(() => stale(2));
  await own.waitForTimeout(300);
  await width(160);
  await over.evaluate(() => back());
  await own.waitForFunction(() => document.querySelector('iframe[name=rax-prompt]')?.style.visibility === 'hidden');
  await own.evaluate(() => document.querySelector('#game').focus());
  await own.keyboard.press('BracketLeft'); // (larger pixels, standing alone)
  await width(120);
  await over.waitForFunction(() => words.at(-1) === 4);
  assert.equal(await own.evaluate(() => sessionStorage.getItem('ac-density')), '4');
  await own.reload();
  await width(120);
  await own.waitForFunction(() => window.raxDebug?.().alive);
  const again = await openPrompt();
  assert.equal(await again.evaluate(() => loadedAt), 4, 'a reload keeps the one density');
  await width(120);
  assert.deepEqual(ownErrors, []);
  console.log('Standalone rax and the prompt over it keep one density');
} finally { await browser.close(); await app.close(); }
