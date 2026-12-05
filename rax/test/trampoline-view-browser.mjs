// Inspect the cloth actually sent to the game projector, and capture both sides of an impact.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { TRAMPOLINE } from '../trampoline.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-trampoline-'));
const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [] });
const fixture = `
import {createView} from './view.mjs';
import {Projector} from './project.mjs';
import {STAGE,STAGE_HALF} from './world.mjs';
import {TRAMPOLINE as t, TRAMPOLINE_POSTS, TRAMPOLINE_STEPS, Trampoline} from './trampoline.mjs';
import {boxesOf} from './paint.mjs';
import {trampolineMat,bounceCue,drawTrampoline} from './trampoline-props.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas), bed=new Trampoline();
const draw=Projector.prototype.draw; let expected, seen;
Projector.prototype.draw=function(mesh,...at){
  if(mesh===expected) {
    const heights=[]; let edge=0;
    for(let k=0;k<mesh.length;k+=6){
      heights.push(mesh[k+1]);
      if(Math.abs(Math.abs(mesh[k])-t.half)<1e-4 || Math.abs(Math.abs(mesh[k+2])-t.half)<1e-4)
        edge=Math.max(edge,Math.abs(mesh[k+1]-t.height));
    }
    seen={low:Math.min(...heights),high:Math.max(...heights),edge,at:at.slice(0,3)};
  }
  return draw.call(this,mesh,...at);
};
window.supports=()=>{
  let frame;drawTrampoline(mesh=>{frame ||= boxesOf(mesh)},[]);
  return [...TRAMPOLINE_POSTS,...TRAMPOLINE_STEPS].every(b=>frame.some(f=>
    Math.abs(f.x+t.x-(b.xMin+b.xMax)/2)<.001 && Math.abs(f.y-(b.yMin+b.yMax)/2)<.001 &&
    Math.abs(f.z+t.z-(b.zMin+b.zMax)/2)<.001 && Math.abs(f.w-b.xMax+b.xMin)<.001 &&
    Math.abs(f.h-b.yMax+b.yMin)<.001 && Math.abs(f.d-b.zMax+b.zMin)<.001));
};
window.drawBed=async(mode)=>{
  if(mode==='dip') { bed.press(t.x+.25,t.z-.2,-420); for(let i=0;i<5;i++) bed.step([],1/60); }
  if(mode==='wave') for(let i=0;i<12;i++) bed.step([],1/60);
  const live = mode==='dip' ? bed : bed.snapshot();
  expected=trampolineMat(live); seen=null;
  for(let i=0;i<4;i++) {
    view.render({roomKey:STAGE,half:STAGE_HALF,seat:-1,camera:mode==='under'?{x:t.x,y:1.4,z:t.z,yaw:70,pitch:12}:{x:t.x-6.7,y:t.height+2.6,z:t.z+5.8,yaw:131,pitch:-18},roof:true,bare:true,
      stageScheme:mode==='combat'?'flying-heads':'practice',trampoline:live,items:[],shadows:true,sunAt:.57});
    await new Promise(requestAnimationFrame);
  }
  return seen;
};`;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 720, height: 440 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.route('**/client.mjs*', (r) =>
    r.fulfill({ contentType: 'application/javascript', body: fixture })
  );
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?grain=0&lens=0&fovea=0');
  await page
    .waitForFunction(() => window.drawBed)
    .catch((e) => {
      throw Error(JSON.stringify(errors), { cause: e });
    });
  assert(
    await page.evaluate(() => window.supports()),
    'every visible leg and tread matches the collision faces'
  );
  const pictures = {};
  for (const mode of ['rest', 'dip', 'wave', 'under', 'combat']) {
    const bed = await page.evaluate((m) => drawBed(m), mode);
    if (mode === 'combat') {
      assert.equal(bed, null);
      continue;
    }
    assert.deepEqual(bed.at, [TRAMPOLINE.x, 0, TRAMPOLINE.z]);
    assert(bed.edge < 1e-6);
    if (mode === 'rest') assert(Math.abs(bed.low - TRAMPOLINE.height) < 1e-5);
    if (mode === 'dip') assert(bed.low < TRAMPOLINE.height - 0.2, JSON.stringify(bed));
    if (mode === 'wave') assert(bed.high > TRAMPOLINE.height + 0.04 || bed.low < TRAMPOLINE.height - 0.07);
    const path = process.env.RAX_TRAMPOLINE_CAPTURE;
    if (path) await mkdir(path, { recursive: true });
    const bytes = await page.screenshot(path ? { path: join(path, mode + '.png') } : {});
    pictures[mode] = PNG.sync.read(bytes);
  }
  const { width, height, data } = pictures.rest;
  let changed = 0;
  for (let y = Math.floor(height * 0.38); y < height * 0.7; y++)
    for (let x = Math.floor(width * 0.3); x < width * 0.7; x++) {
      const k = (y * width + x) * 4;
      if (Math.abs(data[k + 1] - pictures.dip.data[k + 1]) > 8) changed++;
    }
  assert(changed > 60, 'the moving mat must deform the visible image: ' + changed);
  assert.deepEqual(errors, []);
  console.log(
    'The practice frame, fixed cloth edge, local sag and returning wave render in Chromium. Combat clears the trampoline.'
  );
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
