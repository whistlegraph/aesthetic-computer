// Interrupt the real protected mixer under a held tone. The game, socket and
// audio clock keep running, just as they would for a dead worklet.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const rows = [], errors = [];
const script = process.env.RAX_SCRIPT_AUDIO === '1';
const app = createRaxServer({guests:true, listHandles:async()=>['tester'], diagnosticsEnabled:true,
  verifyIdentity:async token=>({handle:token, sub:'test:'+token}),
  diagnosticWrite:row=>rows.push(row)});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({args:['--disable-webgl','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:800,height:450}});
  page.on('pageerror',e=>errors.push(e.message));
  await page.addInitScript(()=>{ window.acTOKEN='tester'; });
  if (script) await page.addInitScript(()=>Object.defineProperty(AudioContext.prototype,'audioWorklet',{value:null}));
  await page.goto(base + '/?debug');
  // A key on the guest title can be consumed before the mixer wakes.
  await page.waitForFunction(()=>window.rax?.state().you?.seated && window.raxSfx);
  await page.keyboard.press('KeyZ');
  await page.waitForFunction(()=>window.raxSfx?.limiter && raxAudio().health?.state==='running' &&
    raxAudio().health.path!=='pending');
  assert.equal(await page.evaluate(()=>raxAudio().health.path),script ? 'script' : 'worklet');
  // A held tone is the game signal the watchdog compares the output against.
  await page.evaluate(()=>{ window.heldTone = raxSfx.hold(440,{volume:.05}); });
  const before = await page.evaluate(()=>{
    const s = raxSfx, a = s.audio;
    const probe = a.createAnalyser(), samples = new Float32Array(probe.fftSize);
    s.masterVolume.connect(probe);
    window.hasSignal = () => {
      probe.getFloatTimeDomainData(samples);
      return samples.some(v=>Math.abs(v)>.00001);
    };
    return a.currentTime;
  });
  await page.waitForFunction(()=>hasSignal());
  await page.evaluate(()=>raxSfx.limiter.disconnect());
  await page.waitForFunction(()=>!hasSignal());
  await page.waitForFunction(()=>hasSignal() && raxAudio().recoveries.some(r=>r.why==='silent output'),null,{timeout:10000});
  const after = await page.evaluate(()=>raxAudio());
  assert.ok(after.time>before && after.state==='running');
  async function waitForAudio(condition) {
    const deadline = Date.now()+16000;
    const incident = () => rows.find(r=>r.event==='audio.sample' && condition(r.audio));
    while(!incident() && Date.now()<deadline) await delay(125);
    assert.ok(incident(), JSON.stringify(rows.filter(r=>r.event==='audio.sample')));
    return incident();
  }
  const recovered = await waitForAudio(a=>a.fault==='silent-output' && a.recoveries);
  const {framePace} = await fetch(base+'/stalls').then(r=>r.json());
  const report = framePace.find(r=>r.audio?.fault==='silent-output' && r.audio.recoveries);
  assert.deepEqual(report.audio,recovered.audio);
  assert.equal(report.audio.agent,'chrome');
  assert.ok(report.audio.gapMaxMs>=750);
  // When the frame callback fails repeatedly, the watchdog still sees
  // the silence before a single good frame has renewed the envelope.
  await page.evaluate(()=>{ raxSfx.frame=()=>{}; });
  await page.waitForFunction(()=>!hasSignal() && raxAudio().health.leaseMaxMs>=520,null,{timeout:5000});
  await page.evaluate(()=>{ delete raxSfx.frame; });
  await page.waitForFunction(()=>hasSignal());
  // A busy main thread lets the audio-thread guard fade out. The next
  // frame restores the mix. Neither this nor the player signal needs a crash.
  await page.evaluate(()=>{const until=performance.now()+760; while(performance.now()<until) {}});
  await page.waitForFunction(()=>hasSignal());
  await page.keyboard.press('KeyT');
  await page.keyboard.type('/nosound');
  await page.keyboard.press('Enter');
  const gap = await waitForAudio(a=>a.leaseGaps>0);
  assert.ok(gap.audio.leaseMaxMs>=520);
  await waitForAudio(a=>a.reports===1);
  assert.ok(await page.evaluate(()=>!rax.state().said.some(r=>r.text==='/nosound')));
  assert.doesNotMatch(JSON.stringify(rows),/nosound/);
  assert.deepEqual(errors,[]);
  console.log('Rax detected and restored a silent mixer under a held tone',report.audio);
} finally {
  await browser?.close();
  await app.close();
}
