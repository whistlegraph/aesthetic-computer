// A seated player presses the north stone. An independent spectator sees
// the same spiral rise, including the climber's landing and summit.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, HZ } from '../world.mjs';
import { STONES, OBBY_BUTTON, POOL_SPIKES, stoneAt } from '../obby.mjs';

const app = createRaxServer({guests:true, debugClock:'film', listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
const capture = process.env.OBBY_CAPTURE;
const touch = process.env.OBBY_INPUT === 'touch';
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1&grain=0&lens=0&fovea=0';
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const errors = [];
  async function join(viewer) {
    const viewport = touch && !viewer ? {width:320,height:540}
      : capture ? {width:600,height:400} : {width:360,height:240};
    const page = await browser.newPage({viewport,hasTouch:touch && !viewer,
      reducedMotion:viewer ? 'reduce' : 'no-preference'});
    if (!viewer) await page.addInitScript(()=>{
      window.acTOKEN='tester';
      localStorage.setItem('ac:fps-hud','1');
      localStorage.setItem('rax:debug-until',String(Date.now()+180000));
    });
    // Supply the film camera only for captures. A regular guest follows
    // the player in orbit, which overrides the chosen observation point.
    if (viewer && capture) await page.route('**/film/stage.mjs*', route=>route.fulfill({
      contentType:'application/javascript', body:'export const stage = () => ({camera(){},frame(){}});'
    }));
    page.on('pageerror', e=>{errors.push(e.message); console.error(e.stack);});
    await page.goto(base+(viewer?'&film':''));
    await page.waitForFunction(()=>window.raxDebug?.().tick > 5);
    console.log('Joined',viewer?'viewer':'climber');
    await page.evaluate(async () => {
      void raxSfx.wake();
      const obby = raxSfx.obby.bind(raxSfx);
      window.cues = [];
      raxSfx.obby = (...args) => { cues.push(args[0]); obby(...args); };
      const speakers = raxSfx.obbySpeakers, strike = speakers.strike.bind(speakers);
      window.syllables = [];
      speakers.strike = (...args) => {
        const ok = strike(...args);
        const voice = speakers.voices.get(args[0]);
        syllables.push([args[0],args[2],ok,voice?.gain.gain.value,voice?.pan.panningModel]);
        return ok;
      };
      const {SpatialTones} = await import('./sfx.mjs');
      Object.defineProperty(window,'padVoices',{get:()=>new Map([...speakers.voices]
        .filter(([n])=>speakers.holding(n)).map(([n,v])=>['pad:'+n,v]))});
      window.doubled=[];
      const update = SpatialTones.prototype.update;
      SpatialTones.prototype.update = function(...args) {
        for (const {key} of args[0]) if (key.startsWith('pad:') && padVoices.has(key)) doubled.push(key);
        update.apply(this,args);
      };
    });
    return page;
  }
  const viewer = await join(true);
  const {match} = app.rooms.get(STAGE);
  match.lastWash = null;
  match.now = () => Date.UTC(2026,11,13);
  const shot = async (name, look) => {
    if (!capture) return;
    if (look) {
      await viewer.evaluate(pos=>{
        clearInterval(window.aim);
        window.aim = setInterval(()=>raxLook(pos),16);
      },look);
      await viewer.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve()))));
    }
    await (look?viewer:actor).screenshot({path:capture+'/'+name+'.png'});
  };
  const yaw = OBBY_BUTTON.bearing*180/Math.PI;
  const approach = r=>({x:r*Math.sin(OBBY_BUTTON.bearing),z:r*Math.cos(OBBY_BUTTON.bearing)});
  await shot('ballgate',{x:-9.45,y:1.72,z:0,yaw:-90,pitch:-1});
  await shot('bank',{...approach(6.3),y:2.1,yaw:yaw+12,pitch:-4});
  const actor = await join(false);
  await actor.waitForFunction(()=>raxDebug().seat >= 0 && raxDebug().player?.x != null);
  await actor.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const timerVisible=shown=>document.querySelector('#game').raxStats.hudRegions
    ?.some(r=>r.id==='obby-reset')===shown;
  const seat = await actor.evaluate(()=>raxDebug().seat);
  if (process.env.OBBY_INPUT === 'pad') await actor.evaluate(()=>{
    const pad = {id:'Xbox Controller', connected:true, index:0, mapping:'standard',
      buttons:Array.from({length:17},()=>({pressed:false,value:0})), axes:[0,0,0,0]};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.pressTrigger = async () => {
      pad.buttons[7]={pressed:true,value:1};
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve())));
      pad.buttons[7]={pressed:false,value:0};
    };
  });
  const place = ({x,y,z},who=seat) => Object.assign(match.seats[who].player, {x,z,y:y+CFG.eyeHeight,
    vx:0,vy:0,vz:0,onGround:true,skyEntry:false,obbyRide:undefined});
  const press = async () => {
    const {width,height} = actor.viewportSize();
    if (touch) return actor.touchscreen.tap(width/2,height/2);
    if (process.env.OBBY_INPUT === 'pad') return actor.evaluate(()=>pressTrigger());
    if (process.env.OBBY_INPUT === 'click') return actor.mouse.click(width/2,height/2);
    return actor.keyboard.press('KeyF');
  };
  // A tap on the floor would set a walk destination.
  if (!touch) {
    await actor.mouse.click(160,100);
    await press();
    await actor.waitForTimeout(250);
    assert.ok(!match.obby);
  }
  place({...approach(10.05),y:0});
  await actor.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)<.5,approach(10.05));
  await actor.evaluate(yaw=>raxLook({yaw,pitch:0}),yaw);
  await actor.evaluate(()=>window.raxStatsPanel(true));
  const hasHint = () => !!document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='obby-hint');
  await actor.waitForFunction(hasHint,null,{timeout:12000});
  await shot('ready');
  await press();
  for (const page of [actor, viewer])
    await page.waitForFunction(()=>raxDebug().obby && cues.includes('press'),null,{timeout:10000});
  const start = match.obby.startedAt;
  for (const page of [actor,viewer]) assert.equal(await page.evaluate(()=>raxDebug().obby.startedAt),start);
  await actor.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='scheme'));
  assert.equal(await actor.evaluate(hasHint),false);
  await actor.evaluate(()=>window.raxStatsPanel(false));
  await actor.waitForFunction(timerVisible,true);
  await shot('countdown');
  await shot('rising',{...approach(4),y:2.75,yaw:yaw-19,pitch:0});
  await viewer.waitForFunction(t=>raxDebug().tick>=t && cues.includes('rise'),start+5*HZ,{timeout:16000});
  for (const page of [actor,viewer]) {
    // Decoding and room snapshots don't need a frame from software WebGL.
    await page.waitForFunction(()=>!!raxSfx.obbySpeakers.bank,null,{polling:50,timeout:5000});
    assert.ok(await page.evaluate(count=>{
      const {levels,bank}=raxSfx.obbySpeakers;
      return bank.numberOfChannels===1 && Math.abs(bank.duration-count)<.05 &&
        Array.from({length:count},(_,i)=>Math.max(...levels.slice(i*60,i*60+60))).every(peak=>peak>.4);
    },STONES.length));
  }
  await shot('spiral',{x:0,y:28,z:-32,yaw:0,pitch:-16});
  await shot('spikes',{x:0,y:1.65,z:1.8,yaw:24,pitch:-13});
  await shot('garden',{x:-3.1,y:6.2,z:2.1,yaw:-52,pitch:-37});
  await shot('meadow',{x:-4.8,y:7.3,z:-.2,yaw:-119,pitch:-28});
  await shot('inferno',{x:4.8,y:31.8,z:.2,yaw:61,pitch:-28});
  const deaths = match.seats[seat].deaths || 0;
  for (const i of [0,STONES.length-1]) {
    if (i) {
      // Two software WebGL views can take over a second per frame.
      // Give both cameras time to see the winning stone before it folds.
      await actor.evaluate(()=>window.raxStatsPanel(true));
      await actor.keyboard.press('Shift+Backslash');
      await actor.waitForFunction(()=>raxDebug().simulationRate===.5);
      await actor.evaluate(()=>window.raxStatsPanel(false));
    }
    place(stoneAt(STONES[i],match.obby,match.tick));
    // Read the transient summit state and its voice in the same frame.
    // A sequence of browser round trips can outlast the celebration.
    const results=await Promise.all([actor,viewer].map(async page=>{
      const handle=await page.waitForFunction(({seat,n,actor,cue})=>{
        const run=raxDebug().obby;
        if (!run?.steps.some(([s,k])=>s===seat && k===n)) return false;
        if (actor) {
          const v=window.padVoices?.get('pad:'+n);
          if (!cues.includes(cue) || !(v?.gain.gain.value>.01 && v.src.loopEnd>v.src.loopStart)) return false;
          if (document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='obby-reset')) return false;
        }
        return [run.winner,run.summitAt,run.until];
      },{seat,n:i+1,actor:page===actor,cue:i?'summit':'land'},{timeout:10000}).catch(async error=>{
        const info=await page.evaluate(()=>({run:raxDebug().obby,cues,held:[...padVoices.keys()]}));
        throw Error((page===actor?'climber':'viewer')+' landing '+(i+1)+' '+JSON.stringify(info),{cause:error});
      });
      return handle.jsonValue();
    }));
    if (i) {
      const [winner,summitAt,until]=results[0];
      assert.equal(winner,seat);
      assert.ok(summitAt>start && until-summitAt<5*HZ);
      assert.deepEqual(results[1],results[0]);
    }
    if (i===0) {
      await shot('glow',{x:-3.5,y:4.6,z:3.8,yaw:-50,pitch:-26});
      const partner = match.join();
      const edge=stoneAt(STONES[1],match.obby,match.tick);
      edge.x+=.9*STONES[1].outline[0][0];
      edge.z+=.9*STONES[1].outline[0][1];
      place(edge,partner);
      await actor.waitForFunction(()=>padVoices.has('pad:1') && padVoices.has('pad:2'));
      for (const page of [actor,viewer]) {
        await page.waitForFunction(()=>syllables.length>=2,null,{polling:50,timeout:4000});
        const [full,soft]=await page.evaluate(()=>syllables);
        assert.deepEqual(full.slice(0,3),[1,1,true]);
        assert.equal(full[4],'HRTF');
        assert.equal(soft[0],2);
        assert.ok(Math.abs(soft[1]-.30)<.025 && soft[2]);
        assert.ok(Math.abs(soft[3]/full[3]-soft[1])<.001);
      }
      await actor.evaluate(()=>window.firstTone = padVoices.get('pad:1').src);
      for (const page of [actor,viewer]) await page.waitForFunction(()=>{
        const held=padVoices.get('pad:1');
        return held && raxSfx.audio.currentTime-held.start>1.5 && padVoices.get('pad:2')?.src.loop;
      },null,{polling:50,timeout:5000});
      if (capture) {
        place(stoneAt(STONES[3],match.obby,match.tick),partner);
        await viewer.waitForFunction(()=>raxDebug().obby.steps.some(([,n])=>n===4));
        await shot('under',{x:-3.3,y:1.7,z:-3.55,yaw:-137,pitch:37});
        await shot('rays',{x:-.6,y:1.55,z:-.6,yaw:-137,pitch:12});
      }
      match.leave(partner);
      await actor.waitForFunction(()=>padVoices.size===1 && firstTone===padVoices.get('pad:1')?.src);
    }
    if (capture) await actor.evaluate(pos=>raxLook(pos),
      i ? {yaw:yaw+165,pitch:-42} : {yaw:yaw-123,pitch:-15});
    await shot(i?'summit':'first');
  }
  assert.ok(!await viewer.evaluate(()=>cues.includes('summit')));
  for (const page of [actor,viewer]) {
    const keys=await page.evaluate(()=>syllables.map(v=>v[0]));
    assert.deepEqual(keys,capture?[1,2,4,STONES.length]:[1,2,STONES.length]);
    assert.deepEqual(await page.evaluate(()=>doubled),[]);
  }
  // Both clients return to free play even if the winner never moves.
  for (const page of [actor,viewer])
    await page.waitForFunction(()=>!raxDebug().obby && padVoices.size===0,null,{timeout:15000});
  await actor.waitForFunction(y=>raxDebug().alive && raxDebug().player.y<=y+.05,CFG.eyeHeight);
  // The client predicts the landing ahead of the input reaching the room.
  for (let i=0;i<500 && !match.seats[seat].player.onGround;i++) await delay(20);
  const {onGround,alive,y,vy,obbyRide,obbyGrip}=match.seats[seat].player;
  assert.ok(alive && onGround && !obbyRide && !obbyGrip,JSON.stringify({alive,onGround,y,vy,obbyRide,obbyGrip}));
  assert.equal(match.seats[seat].deaths || 0,deaths);
  assert.equal(await actor.evaluate(()=>cues.filter(c=>c==='summit').length),1);
  assert.ok(!match.obby);
  await shot('won');

  // Start fresh at the same switch. An unfinished course still has its
  // hazards and the cancellable idle countdown.
  place({...approach(10.05),y:0});
  await actor.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)<.5,approach(10.05));
  await actor.evaluate(yaw=>raxLook({yaw,pitch:0}),yaw);
  await actor.waitForFunction(hasHint);
  await press();
  for (const page of [actor,viewer])
    await page.waitForFunction(t=>{
      const run=raxDebug().obby;
      return run?.startedAt>t && run.summitAt==null && !run.steps.length && raxDebug().tick-run.startedAt>60;
    },start);
  const again=match.obby.startedAt;
  place(stoneAt(STONES[0],match.obby,match.tick));
  await actor.waitForFunction(()=>padVoices.has('pad:1'));
  const spike = POOL_SPIKES.find(p=>Math.hypot(p.x,p.z)>5 && p.z>4);
  Object.assign(match.seats[seat].player,{x:spike.x,y:STONES[0].y+CFG.eyeHeight,z:spike.z,
    vx:0,vy:0,vz:0,onGround:false,obbyRide:undefined});
  await actor.waitForFunction(()=>!raxDebug().obby?.steps.length);
  await actor.waitForFunction(()=>padVoices.size===0,null,{timeout:8000});
  assert.equal(match.seats[seat].deaths,deaths+1);
  assert.ok(match.events.some(e=>e.type==='hit' && e.seat===seat && e.item==='spike'));
  assert.ok(match.events.some(e=>e.type==='gib' && e.seat===seat && e.item==='spike' && e.kind==='blast'));
  assert.equal(match.obby.startedAt,again);
  await actor.waitForFunction(timerVisible,true);
  const until=match.obby.until;
  for (const page of [actor,viewer])
    await page.waitForFunction(t=>raxDebug().obby?.until===t,until);
  // The fall and both clients' acknowledgements already spent some of the
  // idle clock. Leave the warning and fold intact even with slow software GL.
  if (!capture) match.obby.until=Math.min(until,match.tick+6*HZ);
  await actor.waitForFunction(ticks=>raxDebug().obby && raxDebug().obby.until-raxDebug().tick<ticks,8*HZ,{timeout:48000});
  await shot('warning');
  for (const page of [actor,viewer])
    await page.waitForFunction(()=>!raxDebug().obby,null,{timeout:20000});
  await actor.waitForFunction(timerVisible,false);
  await shot('reset');
  assert.deepEqual(errors,[]);
  console.log('OBBY AesthetiVox, shared summit, safe fold, replay, spike death and idle reset passed in Chrome with',process.env.OBBY_INPUT || 'F');
} finally {
  await browser?.close();
  await app.close();
}
