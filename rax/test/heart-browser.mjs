// 💓 Render the heartbeat through the real panner (no speaker): full and centred with the ear in the body, quieter and to a side from a third-person boom or a drone, silent far off, never NaN.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { readFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { chromium } from 'playwright';

const dir = new URL('../', import.meta.url), root = new URL('../../', import.meta.url); // (served from the checkout's root: rax reaches into xbox/ and system/)
const server = createServer(async (req, res) => {
  const file = new URL('.' + req.url.split('?')[0], root); // (sfx.mjs reaches world.mjs through phones.mjs, and world.mjs further)
  if (/\.(mjs|js)$/.test(file.pathname) && file.href.startsWith(root.href) && existsSync(file)) {
    res.setHeader('Content-Type', 'application/javascript');
    res.end(await readFile(file));
  } else if (file.pathname.endsWith('/rax/sounds/water.mp3') && file.href.startsWith(root.href)) {
    res.setHeader('Content-Type', 'audio/mpeg');
    res.end(await readFile(file));
  } else res.end('<!doctype html><title>RAX heart</title>');
});
server.listen(0, '127.0.0.1');
await once(server, 'listening');
let browser;
try {
  browser = await chromium.launch({ headless: true, args: ['--mute-audio'], ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}) });
  const page = await browser.newPage();
  await page.goto('http://127.0.0.1:' + server.address().port);
  const hear = (ear, body) => page.evaluate(async ([ear, body]) => {
    const { Sfx, SpatialTones } = await import('/rax/sfx.mjs');
    const rate = 48000, audio = new OfflineAudioContext(2, rate, rate);
    window.AudioContext = function () { return audio; };
    const sfx = new Sfx();
    sfx.heal = sfx.loadScream = () => {};
    Object.defineProperty(sfx, 'ready', { get: () => true });
    await sfx.wake(); await sfx.protected; sfx.frame();
    new SpatialTones(sfx).update([], { ...ear, fx: 0, fy: 0, fz: -1 }, 0); // (facing -z: +x is the right ear)
    let duck = 1;
    audio.suspend(0.5).then(() => { sfx.vitals(true, true, 140, body); audio.resume(); });
    audio.suspend(0.53).then(() => { duck = sfx.pulseMusic.gain.value; audio.resume(); });
    const out = await audio.startRendering(), l = out.getChannelData(0), r = out.getChannelData(1);
    let L = 0, R = 0, finite = true;
    for (let i = 0; i < l.length; i++) { finite &&= Number.isFinite(l[i]) && Number.isFinite(r[i]); L = Math.max(L, Math.abs(l[i])); R = Math.max(R, Math.abs(r[i])); }
    return { L, R, finite, duck };
  }, [ear, body]);
  const chest = { x: 0, y: 1.15, z: 0 };
  const rows = {
    first: await hear({ x: 0, y: 1.7, z: 0 }, chest),
    boom4: await hear({ x: -4, y: 2.2, z: 0 }, chest), // (the body to the right)
    drone10: await hear({ x: 10, y: 3, z: 0 }, chest), // (to the left)
    drone20: await hear({ x: 0, y: 20, z: 0 }, chest),
    far40: await hear({ x: 40, y: 1.7, z: 0 }, chest),
    nanBody: await hear({ x: 0, y: 1.7, z: 0 }, { x: NaN, y: 0, z: 0 }),
  };
  console.table(rows);
  for (const [k, v] of Object.entries(rows)) assert.ok(v.finite && Number.isFinite(v.duck), k);
  const peak = v => Math.max(v.L, v.R);
  assert.ok(Math.abs(rows.first.L - rows.first.R) < 1e-6 && peak(rows.first) > 0.01, 'first person: full and centred');
  assert.ok(rows.boom4.R > rows.boom4.L * 1.3 && peak(rows.boom4) < peak(rows.first) * 0.6, 'a 4 m boom: quieter, to the right');
  assert.ok(rows.drone10.L > rows.drone10.R * 1.3 && peak(rows.drone10) < peak(rows.boom4), '10 m: quieter still, to the left');
  assert.ok(peak(rows.drone20) < peak(rows.drone10) * 0.5, '20 m: nearly gone');
  assert.equal(peak(rows.far40), 0); assert.equal(rows.far40.duck, 1);
  assert.ok(rows.first.duck < rows.boom4.duck && rows.boom4.duck < 1, 'the mix ducks less from further off');
  assert.ok(Math.abs(peak(rows.nanBody) - peak(rows.first)) < 1e-3, 'a body not finite is heard as before');
  console.log('heart: spatial, finite');
  const peaks=await page.evaluate(async()=>{
    const {Sfx}=await import('/rax/sfx.mjs');
    const rate=48000, audio=new OfflineAudioContext(2,rate*4,rate);
    window.AudioContext=function(){ return audio; };
    const sfx=new Sfx();
    sfx.heal=sfx.loadScream=()=>{};
    Object.defineProperty(sfx,'ready',{get:()=>true});
    await sfx.wake(); await sfx.protected; sfx.frame();
    await sfx.prepareWater();
    const schedule=(t,fn)=>audio.suspend(t).then(()=>{sfx.frame();fn();audio.resume();});
    schedule(.2,()=>sfx.vitals(true,false,185,{x:40,y:0,z:0},'beep'));
    schedule(.6,()=>sfx.vitals(false,false,0,null,'flatline'));
    schedule(1.2,()=>sfx.footfall({side:0,travel:.6,accent:false}));
    schedule(1.6,()=>sfx.footfall({side:1,travel:.6,accent:true}));
    schedule(2,()=>sfx.spray(.8));
    schedule(2.5,()=>sfx.breaker({cycle:0,age:5}));
    const samples=(await audio.startRendering()).getChannelData(0);
    return [1.2,1.6,2,2.5,.2,.35,.6,.75,1].map(t=>samples.subarray(t*rate,(t+(t<1.2 ? .09 : .22))*rate)
      .reduce((peak,sample)=>Math.max(peak,Math.abs(sample)),0));
  });
  for (const peak of peaks.slice(0,4)) assert.ok(peak>0 && peak<=1);
  const [beep,gap,start,held,end]=peaks.slice(4);
  console.log({beep,gap,start,held,end});
  assert.ok(beep>.001 && gap<beep*.1);
  assert.ok(start>.001 && held>start*.8 && end<start*.1);

} finally { await browser?.close(); server.close(); }
