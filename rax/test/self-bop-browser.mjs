// node rax/test/self-bop-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, readFile, readdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { raxballVoice } from '../raxball-voice.mjs';
import { CFG, PLAZA } from '../world.mjs';

// Use a short local take in place of the paid voice service. The real
// announcer still chooses the words, serves the clip and sings it.
const clips = new URL('../voice/clips/', import.meta.url);
const mp3 = (await readFile(new URL((await readdir(clips)).find(name => name.startsWith('1-')), clips))).toString('base64');
const lines = [];
const ballVoice = raxballVoice(async text => {
  lines.push(text);
  return {mp3, starts:text.split(' ').map((_,i) => i*.12)};
});
const dir = await mkdtemp(join(tmpdir(), 'rax-self-bop-'));
const app = createRaxServer({stateDir:dir, guests:true, ballVoice, listHandles:async () => ['jumper'],
  resolveHandleColors:async () => null, verifyIdentity:async token => ({handle:token, sub:'test:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--disable-webgl','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:820,height:480}});
  const errors = [], requests = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('response', r => { if (r.url().endsWith('/raxball-voice/t-self-bop')) requests.push(r.status()); });
  await page.addInitScript(() => { window.acTOKEN = 'jumper'; window.RTCPeerConnection = undefined; });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/~plaza?debug&grain=0&lens=0');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const seat = await page.evaluate(() => {
    document.querySelector('#game').setAttribute('data-inspect-hud','');
    window.hits = [];
    window.takes = 0;
    const pop = raxSfx.selfBop.bind(raxSfx), speech = raxSfx.speech.bind(raxSfx);
    raxSfx.selfBop = (...args) => { hits.push(args); return pop(...args); };
    raxSfx.speech = (buf,pt,opts) => {
      const voice = speech(buf,pt,opts);
      if (voice && opts?.spatial && opts.refDistance === 6) takes++;
      return voice;
    };
    return raxDebug().seat;
  });
  const match = app.rooms.get(PLAZA).match, s = match.seats[seat];
  const z = match.half - 1.8;
  Object.assign(s.player, {x:0, z, y:CFG.eyeHeight, vx:0, vy:0, vz:0, yaw:0, pitch:0,
    onGround:true, sitting:false, skyEntry:false, life:s.player.life+1});
  await page.waitForFunction(z => Math.abs(raxDebug().player.z-z) < .05, z);
  await page.mouse.click(400,240);
  await page.evaluate(() => window.raxLook({yaw:0,pitch:0}));
  await page.keyboard.down('KeyC');
  await page.keyboard.down('KeyW');
  await page.keyboard.press('Space');
  await page.waitForFunction(() => window.hits.length > 0, null, {timeout:5000});
  await page.keyboard.up('KeyW');
  await page.keyboard.up('KeyC');
  await page.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'trick-award'));
  await page.waitForFunction(height => window.takes && Math.abs(raxDebug().player.y-height) < .01, CFG.eyeHeight, {timeout:8000});
  assert.equal(s.bops,1);
  assert.equal(s.player.footAward.name,'self bop');
  assert.deepEqual(await page.evaluate(() => hits), [['wall']], 'no echo on confirmation');
  assert.equal(await page.evaluate(() => takes),1);
  assert.deepEqual(requests,[200]);
  assert.ok(lines.includes('Self bop!'));
  assert.deepEqual(errors,[]);
  console.log('The wall flip paid one bop, showed the trick, popped once and played the Prutti call.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
