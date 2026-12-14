import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, prefix: '/rax', verifyIdentity: async handle => ({ handle, sub: 'account:' + handle }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch({ args: process.env.RAX_GPU ? ['--enable-unsafe-webgpu'] : ['--disable-webgl'] });
try {
  const page = await browser.newPage({ viewport: { width: 480, height: 300 } });
  const errors = [];
  page.setDefaultTimeout(20000);
  page.on('pageerror', error => { errors.push(error.message); console.error(error.message); });
  await page.addInitScript(gpu => {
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
    await frame.waitForFunction(() => window.raxDebug?.().alive && window.raxDebug().orbitMix === 0);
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
  await page.route(base + '/prompt', route => route.fulfill({ contentType: 'text/html', body: `
    <script>
      window.sheet = action => parent.postMessage({type:'rax:prompt', action,
        value: action === 'show' ? null : {pixel:3,width:160,height:100}}, location.origin);
      sheet('ready');
    </script>` }));
  await page.keyboard.press('Escape');
  await check(page, 160);
  const prompt = page.frame({ name: 'rax-prompt' });
  await prompt.evaluate(() => { sheet('show'); sheet('grid'); });
  await check(page, 240, false);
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
  await frame.evaluate(() => window.focus());
  await zoom(frame);
  assert.deepEqual(await page.evaluate(() => steps), [1, -1, -1, 0, 0]);
  await check(frame, 240, false);
  await page.evaluate(() => { pixel = 3; grid(); });
  await check(frame, 160);
  assert.deepEqual(errors, []);
  console.log('Embedded zoom, reset, HUD, duck and movement passed');
} finally { await browser.close(); await app.close(); }
