// Two real keyboard paths, including the sounds heard by a remote viewer.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFileSync } from 'node:fs';
import { raxballVoice } from '../raxball-voice.mjs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG } from '../world.mjs';
import { SERVE, GOAL } from '../bowl-soccer.mjs';
import { BALL } from '../ball.mjs';

const mp3 = readFileSync(new URL('../voice/clips/1-21f76cac.mp3', import.meta.url)).toString('base64');
const rendered = [];
const ballVoice = raxballVoice(async text => {
  rendered.push(text);
  return { mp3, starts: [0] };
});
const app = createRaxServer({ballVoice, guests:true, listHandles:async()=>['tester'], verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1';
  const channel = process.env.RAX_CHROME_CHANNEL || undefined;
  const gpu = process.platform==='linux' && channel ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({channel,args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',...gpu]});
  const errors = [];
  async function join(extra) {
    const page = await browser.newPage({viewport:process.env.SOCCER_CAPTURE && extra ? {width:720,height:480} : {width:320,height:200}, reducedMotion:'reduce'});
    if (!extra) await page.addInitScript(()=>{
      if (window !== top) return;
      window.acTOKEN='tester';
      localStorage.setItem('ac:fps-hud','1');
    });
    page.on('pageerror', e=>{errors.push(e.message); console.error(e.message);});
    await page.goto(base+extra);
    await page.waitForFunction(()=>window.raxDebug?.().tick > 5);
    await page.evaluate(() => {
      void raxSfx.wake();
      const soccer = raxSfx.soccer.bind(raxSfx);
      window.cues = [];
      window.calls = [];
      const speech = raxSfx.speech.bind(raxSfx);
      raxSfx.speech = (...args) => {
        if (Number.isFinite(args[2]?.when)) {
          const voice = speech(...args);
          if (!voice) return voice;
          const call = { when: args[2].when, duration: args[0].duration };
          calls.push(call);
          const stop = voice.stop;
          voice.stop = () => {
            if (call.when > raxSfx.audio.currentTime && calls.includes(call)) calls.splice(calls.indexOf(call), 1);
            stop();
          };
          return voice;
        }
        return speech(...args);
      };
      raxSfx.soccer = (...args) => { cues.push(args[0]); soccer(...args); };
    });
    console.log('Connected', extra,await page.evaluate(()=>raxDebug().seat));
    return page;
  }
  const viewer = await join('&film');
  const room = app.rooms.get(STAGE);
  const {match} = room;
  match.lastWash = null;
  match.now = () => Date.UTC(2026,11,13); // dry court throughout the test
  if (process.env.SOCCER_CAPTURE) await viewer.evaluate(()=>setInterval(()=>raxLook({x:-8,y:2.4,z:0,yaw:-90,pitch:-5}),16));
  const actor = await join('');
  await actor.waitForFunction(()=>window.raxDebug().seat >= 0 && window.raxDebug().player?.x != null);
  const seat = await actor.evaluate(()=>raxDebug().seat);
  const here = () => match.seats[seat].player;
  await actor.mouse.click(160,100);
  const hint = () => !!document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='serve-hint');
  assert.equal(await actor.evaluate(hint),false);
  // A wave may have already left a board and skates before the viewer joined.
  const parked = match.bikes.map(b=>b.id);
  await actor.keyboard.press('KeyO');
  await actor.waitForTimeout(300);
  assert.equal(room.bowlBall.panels.phase,'ready');
  assert.deepEqual(match.bikes.map(b=>b.id),parked);
  if (process.env.SOCCER_CAPTURE) await viewer.screenshot({path:process.env.SOCCER_CAPTURE});
  let goals=0;
  for (const key of process.env.SERVE_KEY ? [process.env.SERVE_KEY] : ['click','KeyF','Slash','KeyO']) {
    Object.assign(here(), {x:-10.2,z:SERVE.z+1.1,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true,skyEntry:false});
    await actor.waitForFunction(({x,z})=>{
      const {player,soccer} = raxDebug();
      return soccer?.phase==='ready' && Math.hypot(player.x-x, player.z-z)<3.2 && player.y<2;
    }, SERVE);
    await actor.evaluate(() => window.raxStatsPanel(true));
    const aim = Math.atan2(SERVE.x-here().x, SERVE.z-here().z)*180/Math.PI;
    const faceServe = async () => {
      await actor.evaluate(yaw => raxLook({yaw,pitch:0}), (aim+360)%360);
      await actor.waitForFunction(hint, null, { timeout: 12000 });
    };
    await faceServe();
    await actor.evaluate(yaw => raxLook({yaw,pitch:0}), aim+180);
    await actor.waitForFunction(() => {
      const regions = document.querySelector('#game').raxStats?.hudRegions;
      return regions && !regions.some(r=>r.id==='serve-hint');
    });
    await faceServe();
    if (process.env.SERVE_CAPTURE) await actor.screenshot({path:process.env.SERVE_CAPTURE});
    console.log(key, here().x, here().y, here().z);
    if (key==='click') await actor.mouse.click(160,100);
    else await actor.keyboard.press(key);
    await actor.waitForFunction(()=>raxDebug().soccer?.phase==='countdown');
    await actor.waitForFunction(()=>{
      const regions = document.querySelector('#game').raxStats?.hudRegions;
      return regions?.some(r=>r.id==='scheme') && !regions.some(r=>r.id==='serve-hint');
    }, null, { timeout: 5000 });
    const regions = await actor.evaluate(() => document.querySelector('#game').raxStats.hudRegions);
    const scroll = regions.find(r => r.id === 'scheme');
    assert.ok(scroll.h >= 18 && scroll.y + scroll.h < 100);
    for (const other of regions.filter(r => ['prompt-button','debug-chart','clock'].includes(r.id))) {
      assert.ok(scroll.y >= other.y + other.h || scroll.x + scroll.w <= other.x, other.id);
    }
    if (process.env.COUNT_CAPTURE) await actor.screenshot({path:process.env.COUNT_CAPTURE});
    await viewer.waitForFunction(()=>cues.includes('pop'), null, {timeout:15000});
    await actor.waitForFunction(()=>raxDebug().soccer?.phase==='play');
    assert.equal(room.bowlBall.panels.phase,'play');
    if (process.env.PLAY_CAPTURE) await actor.screenshot({path:process.env.PLAY_CAPTURE});
    for (let i=0; i<60 && room.bowlBall.ball.x<SERVE.x+2; i++) await actor.waitForTimeout(50);
    assert.ok(room.bowlBall.ball.x >= SERVE.x+2, 'ball shot clear of the stone');
    // Supply a single deterministic contact, then let the server score the shot.
    Object.assign(room.bowlBall.ball,{x:-9,y:BALL.r,z:GOAL.z,vx:0,vy:0,vz:0});
    const bodies=match.ballBodies;
    match.ballBodies=()=>{
      match.ballBodies=bodies;
      return [{seat,x:-8.45,y:CFG.eyeHeight,z:GOAL.z,vx:-6,vz:0}];
    };
    goals++;
    await viewer.waitForFunction(()=>raxDebug().soccer?.phase==='ready' && cues.includes('goal'),null,{timeout:15000});
    for (const page of [actor,viewer]) {
      await page.waitForFunction(()=>raxDebug().soccer?.phase==='ready' && cues.includes('goal'));
      assert.deepEqual(await page.evaluate(()=>raxDebug().soccer.scores),[[seat,goals]]);
      await page.waitForFunction(() => calls.length >= 6, null, {timeout: 12000});
      const spoken = await page.evaluate(() => calls.splice(0));
      assert.equal(spoken.length, 6);
      assert.ok(spoken.every((call, i) => call.duration > 0 && Number.isFinite(call.when) &&
        (!i || call.when >= spoken[i-1].when + spoken[i-1].duration)));
      const cues = await page.evaluate(()=>window.cues.splice(0));
      assert.deepEqual(cues.filter(c=>c!=='kick'),['open','pop','net','goal']);
    }
    console.log(key, 'left the panel closed for both clients until the next serve');
  }
  assert.deepEqual(rendered.sort(), ['Ready.', 'Set.', 'Go!', 'Goal!', 'tester wins.', 'Reset.'].sort());
  assert.deepEqual(errors, []);
} finally {
  await browser?.close();
  await app.close();
}
