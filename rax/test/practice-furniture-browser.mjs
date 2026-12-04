// Exercise the live roof, its dial and the rendered cabinet through a complete change of scheme.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, TOWER_DIAL } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-roof-mode-'));
const app = createRaxServer({stateDir:dir, guests:false, listHandles:async () => []});
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:'chrome',args:['--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:640,height:400}});
  const errors = [];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/radio-stream.mjs*', route=>route.fulfill({contentType:'application/javascript',body:`
    export async function mixTimedMP3(a,url,signal,emit) {
      const b=a.createBuffer(1,a.sampleRate*12,a.sampleRate);
      emit(b,0,b.duration,Date.now()+80);
    }`}));
  await page.goto(base+'/?debug&grain=0');
  await page.waitForFunction(() => window.raxDebug?.().tick > 4 && raxDebug().seat === -1);
  const match = app.rooms.get(STAGE).match, seat = match.join();
  const start = match.balloons;
  const camera = {x:TOWER_DIAL.x-1.9,y:TOWER_DIAL.y+.18,z:TOWER_DIAL.z,yaw:90,pitch:-4};
  await page.evaluate(p=>{raxLook(p); return raxSfx.wake();},camera);
  async function waitMode(mode,expectTower) {
    await page.waitForFunction(({mode,expectTower}) => {
      const s=raxDebug();
      return s.stageScheme===mode && s.panels.includes('tower-dial')===expectTower &&
        !!raxSfx.radios?.get('tower')?.playing === expectTower;
    },{mode,expectTower},{timeout:20000}).catch(async err => {
      const s = await page.evaluate(() => { const d=raxDebug(), a=raxSfx; return {mode:d.stageScheme, tick:d.tick, seat:d.seat, origin:d.origin,
        playing:a.radios?.get('tower')?.playing, radios:[...(a.radios?.keys() || [])], ready:a.ready, panels:d.panels}; });
      throw Error(mode + ' ' + JSON.stringify({s,errors}), {cause:err});
    });
    await page.waitForTimeout(150);
  }
  async function grab(name, eye=camera) {
    await page.evaluate(eye => raxLook(eye),eye);
    await page.waitForTimeout(175);
    const bytes = await page.screenshot();
    if (process.env.RAX_ROOF_CAPTURE) await writeFile(join(process.env.RAX_ROOF_CAPTURE, name + '.png'), bytes);
    return PNG.sync.read(bytes);
  }
  await waitMode('practice',true);
  const before = await grab('practice');
  const atlas = () => fetch(base+'/map').then(r=>r.json()).then(m=>m.stage);
  assert.ok((await atlas()).fixtures.radio);
  match.setStageScheme('flying-heads');
  match.openingWaveAt = match.tick + 3600; // Hold enemy spawning while the spectator measures the fixtures.
  await waitMode('flying-heads',false);
  const active = await grab('active');
  assert.deepEqual(Object.keys((await atlas()).fixtures),['schemeSwitch']);
  assert.deepEqual([...new Set(match.walls.filter(b=>b.fixture).map(b=>b.fixture))], ['schemeSwitch']);
  assert.equal(match.balloons,null);
  const settledDecks = () => page.evaluate(() =>
    [...document.querySelectorAll('canvas')].find(c=>c.raxStats?.scenery?.wavePlatforms)?.raxStats.scenery.wavePlatforms);
  const waveOne = await settledDecks();
  assert.deepEqual(waveOne,match.walls.filter(b=>b.wavePlatform));
  await grab('wave-decks',{x:9,y:24,z:11,yaw:-139,pitch:-52});
  // Advance the same transition a cleared wave uses; keep the actors out of its timing.
  match.wave = 2; match.waveChangedAt = match.tick; match.headAt = match.tick + 3600; match.refreshWaveWalls();
  await page.waitForFunction((height) =>
    [...document.querySelectorAll('canvas')].some(c => c.raxStats?.scenery?.wavePlatforms?.[0]?.yMax === height),7.1);
  const waveTwo = await settledDecks();
  assert.deepEqual(waveTwo,match.walls.filter(b=>b.wavePlatform));
  assert.equal((await atlas()).shapes.find(s=>s.role==='wavePlatform').y1, waveTwo[0].yMax);
  await page.evaluate(eye=>raxLook(eye),camera);
  Object.assign(match.seats[seat].player,{x:11,z:0,y:2.8,vy:-8,onGround:false});
  await waitMode('practice',true);
  const after = await grab('restored');
  assert.notEqual(match.balloons,start);
  assert.ok(match.balloons.balls.length);
  assert.ok((await atlas()).fixtures.dispenser);
  const difference = (a,b) => {
    let n=0;
    for(let y=140;y<255;y++) for(let x=245;x<396;x++) {
      const k=4*(y*a.width+x);
      if(Math.max(...[0,1,2].map(c=>Math.abs(a.data[k+c]-b.data[k+c])))>22) n++;
    }
    return n;
  };
  const removed = difference(before,active), restored = difference(active,after);
  assert(removed > 300 && restored > 300, JSON.stringify({removed,restored}));
  assert.deepEqual(errors,[]);
  console.log('The live cabinet, panel, audio, collision and atlas clear during flying-heads; defeat restores the rack and fresh balloon dispenser.', {removed,restored});
} finally {
  await browser?.close(); await app.close(); await rm(dir,{recursive:true,force:true});
}
