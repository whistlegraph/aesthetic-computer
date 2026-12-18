// Exercise real account handoffs without moving either screen's player.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { STAGE, PROTOCOL } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-mirror-hint-'));
const app = createRaxServer({stateDir, guests:true, oneRoom:true,
  listHandles:async()=>['watcher'], verifyIdentity:async handle=>({handle, sub:'test:'+handle})});
let browser, other;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL || undefined;
  browser = await chromium.launch({channel, args:['--enable-unsafe-swiftshader',
    ...(channel && process.platform === 'linux' ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const page = await browser.newPage({viewport:{width:960, height:540}});
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e); });
  await page.addInitScript(() => {
    window.acTOKEN = 'watcher';
    sessionStorage.setItem('ac-density', '2');
    const pad = {index:0, id:'Xbox Controller', mapping:'standard', connected:true, axes:[0,0,0,0],
      buttons:Array.from({length:17}, () => ({value:0, pressed:false}))};
    Object.defineProperty(navigator, 'getGamepads', {value:()=>[pad]});
    window.pressY = pressed => pad.buttons[3] = {value:+pressed, pressed};
  });
  await page.goto('http://' + host + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0);
  const seat = await page.evaluate(() => {
    document.querySelector('#game').setAttribute('data-inspect-hud','');
    return raxDebug().seat;
  });
  const watching = async (instruction, name) => {
    await page.waitForFunction(instruction => {
      const canvas = document.querySelector('#game');
      return raxDebug().seat < 0 && canvas.ariaLabel.startsWith('Just watching.') &&
        canvas.ariaLabel.endsWith(instruction) && canvas.raxStats.hudRegions?.some(r=>r.id==='mirror-view');
    }, instruction);
    const box = await page.evaluate(() => {
      const {grid, hudRegions} = document.querySelector('#game').raxStats;
      return {grid, hint:hudRegions.find(r=>r.id==='mirror-view'), extra:hudRegions.some(r=>r.id==='hold' || r.id==='guest-view')};
    });
    const {hint, grid} = box;
    assert.ok(hint.x >= 0 && hint.x+hint.w <= grid.width && hint.y >= 0 && hint.y+hint.h <= grid.height);
    assert.equal(box.extra, false);
    if (process.env.RAX_MIRROR_CAPTURE)
      await page.screenshot({path:join(process.env.RAX_MIRROR_CAPTURE, name+'.png')});
    return hint;
  };
  const playing = () => page.waitForFunction(seat => {
    const canvas = document.querySelector('#game');
    return raxDebug().seat === seat && !canvas.ariaLabel.includes('Just watching') &&
      canvas.raxStats.hudRegions?.every(r=>r.id!=='mirror-view');
  }, seat);
  other = new WebSocket('ws://'+host+'/play?room='+STAGE+'&protocol='+PROTOCOL, {headers:{authorization:'Bearer watcher'}});
  await once(other, 'open');
  await watching('Press Q to play here.', 'mirror-keys');
  await page.keyboard.press('q');
  await playing();
  other.send(JSON.stringify({type:'take-body'}));
  await watching('Press Q to play here.', 'mirror-keys-return');
  // A right-stick gesture changes the prompt without taking control.
  await page.evaluate(() => navigator.getGamepads()[0].axes[2] = .55);
  const pad = await watching('Hold Y, then release to play here.', 'mirror-pad');
  await page.evaluate(() => navigator.getGamepads()[0].axes[2] = 0);
  await page.setViewportSize({width:320, height:568});
  await page.waitForFunction(() => document.querySelector('#game').raxStats.grid.width <= 160);
  const compact = await watching('Hold Y, then release to play here.', 'mirror-compact');
  assert.ok(compact.h > pad.h && compact.w < pad.w, 'wrap the action below the status');
  await page.setViewportSize({width:960, height:540});
  await page.waitForFunction(() => document.querySelector('#game').raxStats.grid.width > 160);
  await page.evaluate(() => pressY(true));
  const ready = await watching('Release Y to play here.', 'mirror-release');
  assert.deepEqual(ready, pad);
  await page.evaluate(() => pressY(false));
  await playing();
  assert.deepEqual(errors, []);
  console.log('Q and hold-release Y each returned the same player. The mirror hint cleared both times.');
} finally {
  other?.terminate();
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
