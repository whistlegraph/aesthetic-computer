// Fall from above the rail and return without pressing a key.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir } from 'node:fs/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { HZ, SWIM_TICKS, SINK_TICKS } from '../world.mjs';

const out = process.argv[2] || new URL('../../tmp/rax/', import.meta.url).pathname;
await mkdir(out, { recursive: true });
const slowShots = !!(process.env.RAX_WGPU || process.env.RAX_GL) && !process.env.RAX_PACING;
const app = createRaxServer({ guests: true, debugClock: slowShots, prefix: '/rax' });
app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const browser = await chromium.launch({ headless: process.env.RAX_HEADLESS === '1', ...(process.env.RAX_CHROME ? { executablePath: process.env.RAX_CHROME } : {}), args: ['--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--enable-unsafe-webgpu', ...(process.platform==='darwin' ? [] : ['--use-angle=gl']), '--ignore-gpu-blocklist', '--enable-unsafe-swiftshader'] });
const errors = [];
let snap = null, failed = false, approach = null;
try {
  const page = await (await browser.newContext({ viewport: { width: 480, height: 300 }, reducedMotion:'no-preference' })).newPage();
  // Exercise the same WebGPU passes on software-only test machines.
  if (process.env.RAX_WGPU) await page.route('**/lens-host.mjs*', async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace(/if \(info\.isFallbackAdapter .*\) \{/, 'if (false) {');
    await route.fulfill({ response, body });
  });
  if (slowShots) await page.addInitScript(() => {
    if (window.top===window) localStorage.setItem('rax-stats', '1');
  });
  page.on('console', msg => {
    if (/validation error|INVALID_OPERATION|error while parsing WGSL/i.test(msg.text())) errors.push(msg.text().slice(0,600));
  });
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('websocket', (socket) => socket.on('framereceived', ({ payload }) => { try { const data = JSON.parse(payload.toString()); if (data.type === 'snapshot') {
    snap = data;
    // A screenshot can take longer than the last few metres of the fall.
    const player = snap.players.find(Boolean);
    if (player?.skyEntry && player.reborn && !player.onGround) approach = player.vy;
  } } catch {} }));
  await page.goto(`http://127.0.0.1:${app.server.address().port}/rax/?debug${process.env.RAX_GL ? "&gl" : ""}`);
  await page.locator('canvas#game').waitFor({ state: 'visible' });
  // Measure the portrait on a clean frame without opening the stats chart.
  await page.locator('canvas#game').evaluate(canvas=>canvas.setAttribute('data-inspect-hud',''));
  for (let k = 0; k < 400 && !snap?.players?.some(Boolean); k++) await delay(50);
  await delay(3000);
  await page.locator('canvas#game').click();
  const room = [...app.rooms.values()].find((r) => r.match.seats.some((s) => s?.player));
  // Leave enough frames for screenshots on software renderers.
  if (slowShots) {
    for (let i=0; i<2; i++) {
      await page.keyboard.press('Shift+Backslash');
      await delay(600);
      for (let n=0; n<40 && app.clock.rate() !== .5**(i+1); n++) await delay(50);
    }
    assert.equal(app.clock.rate(), .25);
    await page.keyboard.press('Backquote');
  }
  // Keep an overtopping wave out of this run.
  const calm = Date.UTC(2026, 11, 13);
  room.match.now = () => calm;
  const portrait = async name => {
    const {grid,box}=await page.locator('#game').evaluate(canvas=>{
      const {grid,hudRegions}=canvas.raxStats;
      return {grid,box:hudRegions?.find(r=>r.id==='portrait')};
    });
    assert.ok(box,'the player portrait occupies a HUD region');
    const {width, height, data} = PNG.sync.read(await page.screenshot({path: `${out}/${name}.png`}));
    const colors = new Map();
    const x0=Math.max(0,Math.floor(box.x*width/grid.width));
    const y0=Math.max(0,Math.floor(box.y*height/grid.height));
    const x1=Math.min(width,Math.ceil((box.x+box.w)*width/grid.width));
    const y1=Math.min(height,Math.ceil((box.y+box.h)*height/grid.height));
    for (let y=y0; y<y1; y++) for (let x=x0; x<x1; x++) {
      const color = data.readUIntBE((y*width+x)*4, 3);
      colors.set(color, (colors.get(color) || 0) + 1);
    }
    return colors;
  };
  await page.evaluate(() => {
    const sfx = window.raxSfx, boom = sfx.landingBoom, vitals = sfx.vitals;
    const heart = window.heart = { kicks:[], cracks:0, red:false, split:false, blue:false };
    sfx.vitals = function(beat, inhale, bpm, body, monitor, panic) {
      if (panic && beat && this.ready) heart.kicks.push(Math.round(bpm));
      if (monitor === 'flatline') heart.cracks++;
      return vitals.apply(this, arguments);
    };
    window.booms = 0;
    const sweep = window.sweep = { min:Infinity, max:0, continuous:true, bend:0 };
    let voice, previous;
    window.framesSeen = [];
    function observe() {
      const lens = window.raxLens, now = sfx.screams?.get('own');
      if (lens) {
        const [edge, split] = lens.pulse || [0,0];
        if (edge > .5 && !heart.cracks) heart.red = true;
        if (split > 0 && heart.cracks) heart.split = true;
        if (edge < -.3 && heart.split) heart.blue = true;
        if (lens !== previous && (lens.seaBend > 0 || window.framesSeen.length)) {
          window.framesSeen.push([performance.now(), lens.crossing, lens.scaleY, lens.seaBend, lens.form, lens.eyeY]);
        }
        previous = lens;
        sweep.min = Math.min(sweep.min, lens.scaleY);
        sweep.max = Math.max(sweep.max, lens.scaleY);
        sweep.bend = Math.max(sweep.bend, lens.seaBend);
        if (lens.form > .1 && lens.form < .8 && now?.source?.positionX) sweep.emitter = true;
        if (lens.crossing > .1 && now?.air) voice ??= now;
        if (voice && lens.crossing === 0 && lens.seaBend > .45) sweep.carried = now === voice;
        if (voice && lens.seaBend > .45 && now !== voice) sweep.continuous = false;
      }
      if (!window.booms) requestAnimationFrame(observe);
    }
    observe();
    sfx.landingBoom = function(at) {
      if (at === null) window.booms++;
      return boom.call(this, at);
    };
  });
  const body = room.match.seats.find((s) => s?.player).player;
  Object.assign(body, { x: 0, z: -21, y: 8, vx: 0, vy: 0, vz: 0, onGround: false, skyEntry:false, pitch:0 });
  const first = body.life;
  const me = () => snap.players.find(Boolean);
  if (process.env.RAX_PACING) {
    // No screenshots or polling of the canvas during this run.
    await page.waitForFunction(() => window.booms > 0, null, {timeout:20000});
    const {framesSeen:seen, sweep} = await page.evaluate(() => ({framesSeen:window.framesSeen, sweep:window.sweep}));
    const steps = seen.slice(1).map((b,i) => b.map((v,k) => v-seen[i][k]));
    const times = steps.map(s => s[0]).sort((a,b) => a-b);
    const changes = steps.filter((s,i) => seen[i][1] && seen[i+1][1]);
    const worst = k => Math.max(...steps.map(s=>Math.abs(s[k])));
    const firstLive = steps.findIndex((s,i) => seen[i][4] === 0 && seen[i+1][4] > 0);
    const handoff = steps[firstLive];
    // Measure over time, not a fixed frame count on a variable refresh display.
    const b = seen[firstLive+1];
    const a = seen.findLast(f => (b[0]-f[0])*app.clock.rate() >= 180);
    const speed = 1000*(a[5]-b[5])/(b[0]-a[0])/app.clock.rate();
    const maxCross = Math.max(...changes.map(s=>s[1]));
    const back = changes.filter(s => s[1]<0).length;
    const stuck = changes.filter(s => s[1]===0).length;
    console.log('rendered frames', {n:times.length, median:times[times.length>>1], p95:times[Math.floor(times.length*.95)],
      max:times.at(-1), over50:times.filter(t=>t>50).length, back, stuck, cross:changes.length,
      maxCross, maxScaleChange:worst(2), maxBend:worst(3), maxForm:worst(4),
      handoffMeters:-handoff[5], speed});
    assert.ok(changes.length > 20 && sweep.emitter && sweep.carried && sweep.continuous);
    assert.ok(speed > 19 && speed < 25, 'keep falling through the first live pose');
    assert.ok(handoff[5] < 0 && -handoff[5] < .1 + .028*handoff[0]*app.clock.rate(), 'no camera snap');
    assert.equal(worst(2), 0, 'fixed projection throughout the crossing');
    assert.equal(stuck+back, 0, 'the crossing advances on every new frame');
    assert.ok(maxCross < .042 && worst(4) < .12, 'no jumps in blend or body growth');
  } else {
    for (let i=0;i<1200 && !(me()?.z < -20 && me().y < 4);i++) await delay(10);
    let falling = await portrait('fall');
    for (let i=0; i<6 && !(falling.get(0xffe066) > 80) && !me().swimming; i++) {
      falling = await portrait('fall');
    }
    assert.ok(falling.get(0xffe066) > 80, 'yellow scream face');
    for (let i=0;i<200 && !me()?.swimming;i++) await delay(50);
    assert.ok(me().swimming && !me().rope);
    console.log('in the sea:', 'swimming', !!me().swimming, 'rope', JSON.stringify(me().rope));
    let drowning = await portrait('swim');
    if (!(drowning.get(0x83faff) > 80)) drowning = await portrait('swim');
    assert.ok(drowning.get(0x83faff) > 80 && drowning.get(0xffffff) >= 16, 'cyan scream and bubbles');
    await page.waitForFunction(() => window.raxLens?.crossing > .32, null, {timeout:8000});
    const lens = await page.evaluate(() => ({...window.raxLens, tones:window.raxSfx.screams?.get('own')?.tones?.length}));
    assert.equal(lens.tones, 3, 'the underwater voice is humming');
    console.log(lens.backend, 'crossing', lens.crossing, 'at', me().seaTicks/HZ, 'seconds');
    if (process.env.RAX_WGPU || process.env.RAX_GL) assert.equal(lens.backend, process.env.RAX_WGPU ? 'webgpu' : 'webgl2');
    assert.ok(lens.crossing < .72 && me().seaTicks > SWIM_TICKS && me().seaTicks < SWIM_TICKS + SINK_TICKS);
    assert.equal(await page.locator('[data-rax-sea-light]').count(),0);
    await page.screenshot({ path: `${out}/sink.png` });
    await page.waitForFunction(() => window.raxLens?.crossing > .58, null, {timeout:8000});
    await page.screenshot({ path: `${out}/through.png` });
    for (let i=0;i<400 && me().life===first;i++) await delay(50);
    await page.waitForFunction(() => window.raxLens?.crossing === 0, null, {timeout:8000});
    assert.ok(me().life===first+1 && me().skyEntry);
    console.log('returned above the bowl at', me().y.toFixed(2));
    const back = await portrait('return');
    assert.ok(!back.has(0x052344) && !back.has(0x380c28), 'live portrait returns');
    await page.waitForFunction(() => window.raxLens?.form > .44, null, {timeout:8000});
    await page.screenshot({ path: `${out}/forming.png` });
    for (const [name, amount] of [['twist',.78], ['unwind',.32]]) {
      await page.waitForFunction(limit => window.raxLens.seaBend < limit, amount, {timeout:8000/app.clock.rate()});
      assert.ok(await page.evaluate(() => window.raxLens.seaBend > 0));
      await page.screenshot({ path: `${out}/${name}.png` });
    }
    for (let i=0; i<600/app.clock.rate() && !me().onGround; i++) {
      await delay(20);
    }
    assert.ok(me().onGround && me().life === first+1 && !me().reborn,
      `expected landing on life ${first+1}, got life ${me().life} at y=${me().y} vy=${me().vy} reborn=${me().reborn}`);
    assert.ok(approach < -24 && approach > -32, `full speed to touchdown: ${approach}`);
    console.log('last downward speed before landing', (-approach).toFixed(2), 'm/s');
    await delay(140/app.clock.rate());
    await page.screenshot({ path: `${out}/land.png` });
    await page.waitForFunction(() => window.booms > 0, null, {timeout:3000});
    assert.equal(await page.evaluate(() => window.booms), 1);
    const sweep = await page.evaluate(() => ({...window.sweep, end:window.raxLens.scaleY, settled:window.raxLens.seaBend}));
    console.log('lens and breath', sweep);
    assert.ok(sweep.min > 0 && sweep.continuous && sweep.carried);
    assert.equal(sweep.max, sweep.min, 'fixed projection from splash to landing');
    assert.equal(sweep.end, sweep.min);
    assert.equal(sweep.bend, 1);
    assert.equal(sweep.settled, 0);
  }
  const heart = await page.evaluate(() => ({...window.heart, settled:window.raxLens.pulse}));
  console.log('heart', heart);
  assert.ok(heart.kicks[0]>=150 && Math.max(...heart.kicks)>=240);
  assert.equal(heart.cracks,1);
  assert.ok(heart.red && heart.split && heart.blue && !heart.settled);
} catch (e) { failed = true; console.error(e); }
finally { await browser.close(); app.server.close(); }
console.log(errors.length ? 'page errors:\n' + [...new Set(errors)].join('\n') : 'no page errors');
process.exit(failed || errors.length ? 1 : 0);
