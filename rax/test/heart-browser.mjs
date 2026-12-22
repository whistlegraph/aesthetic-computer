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
    sfx.heal = () => {};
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
    sfx.heal=()=>{};
    Object.defineProperty(sfx,'ready',{get:()=>true});
    await sfx.wake(); await sfx.protected; sfx.frame();
    const schedule=(t,fn)=>audio.suspend(t).then(()=>{sfx.frame();fn?.();audio.resume();});
    schedule(.2,()=>sfx.vitals(true,false,185,{x:40,y:0,z:0},'beep'));
    schedule(.6,()=>sfx.vitals(false,false,0,null,'flatline'));
    schedule(.95); // Keep the mix open for the last descending note.
    schedule(1.2,()=>sfx.footfall({side:0,travel:.6,accent:false}));
    schedule(1.6,()=>sfx.footfall({side:1,travel:.6,accent:true}));
    schedule(2,()=>sfx.spray(.8));
    schedule(2.5,()=>sfx.breaker({cycle:0,age:5}));
    const samples=(await audio.startRendering()).getChannelData(0);
    return [1.2,1.6,2,2.5,.2,.35,.6,.75,.89,1.1].map(t=>samples.subarray(t*rate,(t+(t<1.2 ? .09 : .22))*rate)
      .reduce((peak,sample)=>Math.max(peak,Math.abs(sample)),0));
  });
  for (const peak of peaks.slice(0,4)) assert.ok(peak>0 && peak<=1);
  const [beep,gap,start,held,last,end]=peaks.slice(4);
  console.log({beep,gap,start,held,last,end});
  assert.ok(beep>.001 && gap<beep*.1);
  assert.ok(start>.001 && held>start*.8 && last>.01 && end<start*.1);

  const dive = await page.evaluate(async () => {
    const {Sfx} = await import('/rax/sfx.mjs');
    const {DROWNING_BPM, seaDub} = await import('/rax/gait.mjs');
    const rate = 48000, audio = new OfflineAudioContext(2,rate*2,rate);
    window.AudioContext = function() { return audio; };
    const sfx = new Sfx();
    sfx.heal = () => {};
    Object.defineProperty(sfx,'ready',{value:true});
    await sfx.wake(); await sfx.protected; sfx.frame();
    sfx.waterAt(1);
    const cue = (t,beat,bpm,monitor) => audio.suspend(t).then(() => {
      sfx.frame();
      sfx.vitals(beat,false,bpm,null,monitor,1);
      return audio.resume();
    });
    cue(.3,true,DROWNING_BPM,'beep');
    cue(.54,true,DROWNING_BPM,'beep');
    cue(.59,false,0,'flatline'); // Interrupt the pair before its second kick.
    let heartGain;
    audio.suspend(.66).then(()=>{heartGain=sfx.pulseHeart.gain.value;return audio.resume();});
    cue(.84,true,190,null);
    // A silent stereo source comes and goes under the mono hum. A filter
    // losing its history here makes a click even though no splash is audible.
    const splash = audio.createBufferSource();
    splash.buffer = audio.createBuffer(2, rate, rate);
    audio.suspend(1.35).then(() => {
      sfx.frame();
      sfx.seaHum('own',null,1);
      audio.resume();
    });
    audio.suspend(1.55).then(() => {
      sfx.frame();
      splash.connect(sfx.output);
      splash.start();
      audio.resume();
    });
    audio.suspend(1.72).then(() => {
      sfx.frame();
      splash.disconnect();
      audio.resume();
    });
    const samples = (await audio.startRendering()).getChannelData(0);
    const peak = (t,s=.04) => samples.subarray(t*rate,(t+s)*rate)
      .reduce((out,v)=>Math.max(out,Math.abs(v)),0);
    const step = samples.subarray(1.5*rate,1.8*rate)
      .reduce((out,v,i,data)=>i ? Math.max(out,Math.abs(v-data[i-1])) : 0,0);
    return { kick:peak(.31), dub:peak(.31+seaDub(DROWNING_BPM)), space:peak(.48),
      flatline:peak(.59), interrupted:peak(.65), heartGain, drop:peak(.85), end:peak(1.25),
      hum:peak(1.65), step };
  });
  console.log(dive);
  assert.ok(dive.kick>.05 && dive.kick<.14 && dive.dub>.03 && dive.dub<dive.kick && dive.space<.01);
  assert.ok(dive.flatline>.005 && dive.flatline<dive.kick && dive.heartGain<.001 && dive.interrupted<.03);
  assert.ok(dive.drop>.05 && dive.drop<.14 && dive.end<.01);
  assert.ok(dive.hum>.01 && dive.step<.004, 'the hum stays smooth as stereo sounds end');
} finally { await browser?.close(); server.close(); }
