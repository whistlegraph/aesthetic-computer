// node rax/test/trampoline-pad-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { TRAMPOLINE as mat, Trampoline } from '../trampoline.mjs';
import { STAGE } from '../world.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
  });
  const page = await browser.newPage({ viewport: { width: 730, height: 480 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript((latency) => {
    localStorage.setItem('rax-stats','1');
    window.clicks=[];
    const set=AudioParam.prototype.setValueAtTime;
    AudioParam.prototype.setValueAtTime=function(f,t) {
      if (f===720 || f===1000) clicks.push({f,t});
      return set.call(this,f,t);
    };
    const pad = {
      id: 'Xbox Controller',
      index: 0,
      connected: true,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
    };
    window.steer = back => { pad.axes[1] = back; };
    window.press = (index, pressed) => {
      pad.buttons[index] = { pressed, value: Number(pressed) };
      pad.timestamp=performance.now();
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.rx = [];
    const WS = window.WebSocket;
    window.WebSocket = class extends WS {
      send(data) {
        if(!latency) return super.send(data);
        const now=performance.now(), jitter=18*Math.sin((this.n=(this.n || 0)+1)*2.3);
        const arrival=this.sent=Math.max(this.sent || 0,now+78+jitter);
        setTimeout(()=>{ if(this.readyState===1) super.send(data); },arrival-now);
      }
      set onmessage(fn) {
        if(!latency || !fn) { super.onmessage=fn; return; }
        super.onmessage=ev=>{
          const now=performance.now(), jitter=16*Math.sin((this.m=(this.m || 0)+1)*1.7);
          const arrival=this.heard=Math.max(this.heard || 0,now+71+jitter);
          setTimeout(()=>fn.call(this,ev),arrival-now);
        };
      }
      get onmessage() { return super.onmessage; }
      constructor(...args) {
        super(...args);
        this.addEventListener('message', (ev) => {
          const data = JSON.parse(ev.data);
          if (data.type === 'snapshot') {
            window.rx.push(data);
            if (window.rx.length > 120) window.rx.shift();
          }
        });
      }
    };
  }, !!process.env.RAX_TRAMPOLINE_NET);
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && rx.at(-1)?.trampoline);
  await page.keyboard.press('Alt'); // Browser gesture unlocks the normal Web Audio output.
  const seat = await page.evaluate(() => raxDebug().seat);
  const p = app.rooms.get(STAGE).match.seats[seat].player;
  Object.assign(p, {
    x: mat.x,
    z: mat.z,
    y: mat.height + 1.7,
    onGround: true,
    vx: 0,
    vy: 0,
    vz: 0,
    life: p.life + 1,
  });
  await page.waitForFunction(() => !!rx.at(-1).players[raxDebug().seat]?.trampoline);
  await page.evaluate(() => press(1, true));
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.trampoline?.charge >= 0.999);
  await page.evaluate(() => press(0, true));
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat].vy > 18);
  await page.evaluate(() => { press(0, false); steer(.55); });
  await page.waitForFunction(() =>
    rx.some((row) => row.players[raxDebug().seat]?.footAward?.name === 'triple backflip'),
  );
  const wearingWings = await page.evaluate(() =>
    rx.some((row) => row.players[raxDebug().seat]?.wings !== undefined),
  );
  assert.equal(wearingWings, false, 'a full trampoline flight uses no wings');
  await page.evaluate(() => { press(1, false); steer(0); });
  // Begin a fresh series, from a settled bed and without the crouch assist.
  const match = app.rooms.get(STAGE).match;
  const captured=[];
  const input=match.input;
  match.input=function(s,cs) {
    // Emulated browser delays sit above localhost WebSocket ping frames.
    if(process.env.RAX_TRAMPOLINE_NET && this.seats[s]) this.seats[s].link={rtt:149,jitter:18};
    for(const c of cs || []) if(Number.isFinite(c.matTapTick)) captured.push(this.tick-c.matTapTick);
    return input.call(this,s,cs);
  };
  const rider = match.seats[seat].player;
  match.trampoline = new Trampoline();
  delete rider.trampoline;
  delete rider.trampolineBeat;
  Object.assign(rider, {
    x: mat.x,
    z: mat.z,
    y: mat.height + 1.7,
    crouchT: 0,
    onGround: true,
    vx: 0,
    vy: 0,
    vz: 0,
    life: rider.life + 1,
  });
  await page.waitForFunction(
    (life) =>
      rx.at(-1).players[raxDebug().seat]?.life === life &&
      rx.at(-1).players[raxDebug().seat]?.trampolineBeat?.phase === 'ready',
    rider.life,
  );
  async function tapA() {
    await page.evaluate(async () => {
      press(0, true);
      await new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
      press(0, false);
    });
  }
  await tapA();
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.trampolineBeat?.phase === 'rise');
  // Read the same predicted clock the rider hears and sees. Press and release
  // the simulated physical button; the room independently judges each edge.
  const played = await page.evaluate(async () => {
    const launches=[], struck=[], end=performance.now()+8500;
    let playedSlot=0;
    while (performance.now()<end && launches.length<2) {
      const stats=document.querySelector('#game').raxStats, b=stats.trampolineBeat, g=b?.groove;
      if (g) {
        const tick=stats.matPhase, slot=Math.round(tick/30);
        const down=slot>playedSlot && tick>=slot*30-1 && tick<=slot*30+2;
        if (down) { playedSlot=slot; struck.push(b.phase); press(0,true); }
        else if (tick>=playedSlot*30+3) press(0,false);
      }
      const server=rx.at(-1).players[raxDebug().seat].trampolineBeat;
      if (server?.phase==='rise' && server.streak===launches.length+1)
        launches.push(server.launch);
      await new Promise(requestAnimationFrame);
    }
    press(0,false);
    return {launches,struck,clicks, hud:document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='trampoline-timing')};
  });
  assert.equal(played.launches.length,2,JSON.stringify(played));
  assert.ok(played.launches[1]>played.launches[0]+2);
  assert.ok(played.hud);
  assert.ok(played.clicks.some(c=>c.f===1000) && played.clicks.filter(c=>c.f===720).length>=3);
  assert.ok(played.clicks.some((c,i,a)=>i && Math.abs(c.t-a[i-1].t-.5)<.09));
  assert.ok(played.struck.length>=4 && played.struck.some(p=>p==='rise'||p==='fall'));
  assert(captured.length>=4);
  if(process.env.RAX_TRAMPOLINE_NET) {
    const ordered=[...captured].sort((a,b)=>a-b), median=ordered[Math.floor(ordered.length/2)];
    assert(median>=2 && median<10,JSON.stringify(captured));
    console.log('Delayed physical A edges ('+captured.length+'), median capture-to-room receipt '+Math.round(median*1000/60)+' ms. Rebound speeds '+played.launches.map(n=>n.toFixed(1)).join(', ')+' m/s.');
  }
  if(process.env.RAX_TRAMPOLINE_CAPTURE) await page.screenshot({path:process.env.RAX_TRAMPOLINE_CAPTURE});
  assert.deepEqual(errors, []);
  console.log(
    'Xbox B charges the shared bed, A launches it, and an uninterrupted B tuck lands a triple, and repeated metronome A taps in flight build two stronger rebounds.',
  );
} finally {
  await browser?.close();
  await app.close();
}
