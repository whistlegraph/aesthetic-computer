// A seated player presses the north stone. An independent spectator sees
// the same spiral rise, including the climber's landing and summit.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, HZ, DEBUG_RATES } from '../world.mjs';
import { WASH_END } from '../bowl-ship.mjs';
import { STONES, FIRE_BUTTON, stonesFor, OBBY_BUTTON, POOL_SPIKES, WING_POP_TICKS, stoneAt } from '../obby.mjs';
import { WINGS } from '../wings.mjs';

const capture = process.env.OBBY_CAPTURE;
const touch = process.env.OBBY_INPUT === 'touch';

// The listening test starts from the same real button press, clients and
// room, then follows its own route up all twenty pads in score order.
export async function playObby(climb) {
  const app = createRaxServer({guests:true, debugClock:'film', listHandles:async()=>['tester'],
    verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
  let browser;
  try {
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    const channel=process.env.RAX_CHROME_CHANNEL || undefined;
    const gpu=channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
    browser = await chromium.launch({channel,
      args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',...gpu]});
    await pressStone(app,browser,climb);
  } finally {
    await browser?.close();
    await app.close();
  }
}

async function pressStone(app,browser,climbRoute) {
  const base = 'http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1&grain=0&lens=0&fovea=0';
  const errors = [];
  async function join(viewer) {
    const viewport = touch && !viewer ? {width:320,height:540}
      : capture ? {width:600,height:400} : {width:360,height:240};
    const page = await browser.newPage({viewport,...(touch && !viewer && phoneInput),
      reducedMotion:viewer ? 'reduce' : 'no-preference'});
    await page.addInitScript(()=>{
      if (window!==window.top) return;
      window.WebSocket=class extends WebSocket {
        constructor(...args) {
          super(...args);
          this.addEventListener('message',({data})=>{
            if (typeof data!=='string' || !data.includes('"snapshot"')) return;
            const msg=JSON.parse(data);
            if (msg.type==='snapshot') {
              window.prize=msg.items?.find(it=>it.loot==='obby');
              window.torch=msg.items?.find(it=>it.kind==='torch');
            }
          });
        }
      };
    });
    if (!viewer) await page.addInitScript(()=>{
      if (window!==window.top) return;
      window.acTOKEN='tester';
      localStorage.setItem('ac:fps-hud','1');
    });
    // Supply the film camera only for captures. A regular guest follows
    // the player in orbit, which overrides the chosen observation point.
    if (viewer && capture) await page.route('**/film/stage.mjs*', route=>route.fulfill({
      contentType:'application/javascript', body:'export const stage = () => ({camera(){},frame(){}});'
    }));
    page.on('pageerror', e=>{errors.push(e.message); console.error(e.stack);});
    await page.goto(base+(viewer?'&film':''));
    await page.waitForFunction(room=>window.raxDebug?.().tick>5 && raxDebug().room===room,STAGE);
    console.log('Joined',viewer?'viewer':'climber');
    await page.evaluate(async () => {
      // Keep the clients' waterline on the same test tide as the room.
      const {Connection}=await import('./connection.mjs');
      const reply=Connection.prototype.reply;
      Connection.prototype.reply=function(...args) {
        const ok=reply.apply(this,args);
        window.obbyConnection=this;
        if (window.tideOffset!=null) this.utcOffset=window.tideOffset;
        return ok;
      };
      window.setTide=ms=>{
        window.tideOffset=Date.UTC(2026,11,13)+ms-performance.now();
        if (window.obbyConnection) obbyConnection.utcOffset=tideOffset;
      };
      const {SpatialTones} = await import('./sfx.mjs');
      void raxSfx.wake();
      const obby = raxSfx.obby.bind(raxSfx);
      window.cues = [];
      raxSfx.obby = (...args) => { cues.push(args[0]); obby(...args); };
      const speakers = raxSfx.obbySpeakers, strike = speakers.strike.bind(speakers);
      window.syllables = [];
      speakers.strike = (...args) => {
        const ok = strike(...args);
        const voice = speakers.voices.get(args[0]);
        syllables.push([args[0],args[2],ok,voice?.pan.panningModel]);
        return ok;
      };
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
  const wall={...approach(10.9),y:2.74,yaw,pitch:-35};
  await shot('ballgate',{x:-9.45,y:1.72,z:0,yaw:-90,pitch:-1});
  await shot('bank',{...approach(6.3),y:2.1,yaw:yaw+12,pitch:-4});
  const actor = await join(false);
  await actor.waitForFunction(()=>raxDebug().seat >= 0 && raxDebug().player?.x != null);
  await actor.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const timerVisible=shown=>document.querySelector('#game').raxStats.hudRegions
    ?.some(r=>r.id==='obby-reset')===shown;
  const seat = await actor.evaluate(()=>raxDebug().seat);
  const tide=async ms=>{
    match.now=()=>Date.UTC(2026,11,13)+ms;
    await Promise.all([actor,viewer].map(page=>page.evaluate(ms=>setTide(ms),ms)));
    await viewer.waitForFunction(wet=>(raxDebug().obby?.floodAt!=null)===wet,ms<WASH_END*1000);
  };
  if (process.env.OBBY_INPUT === 'pad') await actor.evaluate(()=>{
    const pad = {id:'Xbox Controller', connected:true, index:0, mapping:'standard',
      buttons:Array.from({length:17},()=>({pressed:false,value:0})), axes:[0,0,0,0]};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.steer=down=>{pad.axes[1]=down ? -1 : 0;};
    window.pressTrigger = async () => {
      pad.buttons[7]={pressed:true,value:1};
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve())));
      pad.buttons[7]={pressed:false,value:0};
    };
  });
  const place = ({x,y,z},who=seat) => Object.assign(match.seats[who].player, {x,z,y:y+CFG.eyeHeight,
    vx:0,vy:0,vz:0,onGround:true,skyEntry:false,obbyRide:undefined,fireLift:undefined});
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
  // The wide film views may each take several seconds under software GL.
  // Keep the empty course up for the cameras until the first foot lands.
  if (capture) match.obby.until+=180*HZ;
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
  await shot('wall-empty',wall);
  await shot('meadow',{x:-4.8,y:7.3,z:-.2,yaw:-119,pitch:-28});
  await shot('inferno',{x:4.8,y:31.8,z:.2,yaw:61,pitch:-28});
  const flowerView={x:-3.2,y:4.6,z:2.5,yaw:-43,pitch:-22};
  if (capture) {
    await tide(20000);
    await viewer.waitForFunction(hz=>{
      const {tick,obby}=raxDebug();
      return (tick-obby.floodAt)/hz>12;
    },HZ);
    await shot('floating',flowerView);
    await tide(60000);
  }
  if (climbRoute) {
    await tide(60000);
    await actor.waitForFunction(t=>raxDebug().tick>=t,start+8*HZ,{timeout:30000});
    match.obby.until+=60*HZ;
    await climbRoute({actor,viewer,match,seat,place});
    assert.deepEqual(errors,[]);
    return;
  }
  const deaths = match.seats[seat].deaths || 0;
  // The camera skips from 2 to 4, then fills in 3 on the way to the eyes.
  const tour=capture ? STONES.slice(2,-1).filter(stone=>stone.n!==4) : [];
  const climb=capture ? [2,4,...tour.map(stone=>stone.n)] : [];
  const padShot=async (name,n)=>{
    const {x,y,z}=stoneAt(STONES[n-1],match.obby,match.tick);
    const angle=Math.atan2(STONES[n].x-x,STONES[n].z-z);
    await shot(name,{x:x-Math.sin(angle),y:y+3.8,z:z-Math.cos(angle),yaw:angle*180/Math.PI,pitch:-75});
  };
  let dropAt;
  for (const i of [0,STONES.length-1]) {
    if (i) {
      // Two software WebGL views can take over a second per frame.
      // Give both cameras time to see the winning stone before it folds.
      await actor.evaluate(()=>window.raxStatsPanel(true));
      await actor.keyboard.press('Shift+Backslash');
      await actor.waitForFunction(()=>raxDebug().simulationRate===.5);
      await actor.evaluate(()=>window.raxStatsPanel(false));
    }
    if (!i && capture) {
      // The pen only moves when a player presses the stone.
      await viewer.emulateMedia({reducedMotion:'no-preference'});
      await shot('groove',{x:-5.18,y:5.35,z:6.3,yaw:-148,pitch:-75});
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
          // With a predicted landing the voice is already playing when
          // the room confirms the win, so only the crown tone arrives.
          const heard=cues.includes(cue) || (cue==='summit' && cues.includes('crown'));
          if (!heard || !(v?.gain.gain.value>.01 && v.src.loopEnd>v.src.loopStart)) return false;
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
      assert.equal(match.loot.length,0,'the summit completes before the prize appears');
      dropAt=until;
      if (capture) {
        await viewer.emulateMedia({reducedMotion:'no-preference'});
        await shot('wall-before',{...approach(8.9),y:3.45,yaw,pitch:-29});
        await actor.waitForFunction(t=>raxDebug().tick>=t,summitAt+HZ);
        assert.deepEqual(await actor.evaluate(()=>raxDebug().obby.scores),[[seat,(1<<STONES.length)-1]]);
      }
    }
    if (i===0) {
      if (capture) {
        await viewer.screenshot({path:capture+'/tracing.png'});
        await viewer.emulateMedia({reducedMotion:'reduce'});
      }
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
        assert.equal(full[3],'HRTF');
        assert.equal(soft[0],2);
        assert.ok(Math.abs(soft[1]-.30)<.025 && soft[2]);
        // Joining a sustained note starts at zero and fades in over 12 ms.
        // Compare the actual levels after both gains have settled.
        const ratio=await page.waitForFunction(()=>{
          const a=padVoices.get('pad:1'), b=padVoices.get('pad:2');
          if (!a || !b || raxSfx.audio.currentTime-Math.max(a.start,b.start)<.15) return false;
          return b.gain.gain.value/a.gain.gain.value;
        },null,{polling:50,timeout:5000});
        assert.ok(Math.abs(await ratio.jsonValue()-soft[1])<.001);
      }
      for (const page of [actor,viewer]) {
        const {visited,scores,song}=await page.evaluate(()=>raxDebug().obby);
        assert.equal(song,undefined);
        assert.equal(visited,3);
        assert.deepEqual(scores,[[seat,1],[partner,2]]);
      }
      await shot('duet');
      await shot('wall-duet',wall);
      await actor.evaluate(()=>window.firstTone = padVoices.get('pad:1').src);
      for (const page of [actor,viewer]) await page.waitForFunction(()=>{
        const held=padVoices.get('pad:1');
        return held && raxSfx.audio.currentTime-held.start>1.5 && padVoices.get('pad:2')?.src.loop;
      },null,{polling:50,timeout:5000});
      if (capture) {
        place(stoneAt(STONES[3],match.obby,match.tick),partner);
        await viewer.waitForFunction(()=>raxDebug().obby.steps.some(([,n])=>n===4));
        await shot('wall-skip',wall);
        await padShot('ink-skip',2);
        await shot('under',{x:-3.3,y:1.7,z:-3.55,yaw:-137,pitch:37});
        await shot('rays',{x:-.6,y:1.55,z:-.6,yaw:-137,pitch:12});
      }
      // Bring both players onto the same stone. The new foot changes
      // the spring, while the first singer keeps holding the same vowel.
      const shared=stoneAt(STONES[0],match.obby,match.tick);
      shared.x+=.8*STONES[0].outline[0][0];
      shared.z+=.8*STONES[0].outline[0][1];
      place(shared,partner);
      await Promise.all([actor,viewer].map(page=>page.waitForFunction(()=>{
        const spring=raxDebug().obby?.springs?.[1];
        return spring?.[1]===2 && Math.hypot(spring[2],spring[3])>.35;
      },null,{polling:50,timeout:12000}).catch(async error=>{
        const client=await page.evaluate(()=>raxDebug().obby);
        const feet=[seat,partner].map(i=>{
          const {x,y,z,alive,onGround,obbyRide,obbyGrip}=match.seats[i].player;
          return {x,y,z,alive,onGround,obbyRide,obbyGrip};
        });
        throw Error('Shared pad '+JSON.stringify({feet,room:match.snapshot().obby,client}),{cause:error});
      })));
      for (const page of [actor,viewer]) {
        const {visited,steps,scores}=await page.evaluate(()=>raxDebug().obby);
        assert.equal(visited,capture ? 11 : 3);
        assert.deepEqual(scores,[[seat,1],[partner,capture ? 11 : 3]]);
        assert.deepEqual(steps.map(([,n])=>n),[1,1]);
      }
      await shot('wall-shared',wall);
      await shot('shared',{x:-3.2,y:2.5,z:2.5,yaw:-43,pitch:-14});
      for (const stone of tour) {
        place(stoneAt(stone,match.obby,match.tick),partner);
        await Promise.all([actor,viewer].map(page=>page.waitForFunction(n=>
          padVoices.has('pad:'+n) && (raxDebug().obby.visited & (1<<(n-1))),stone.n,{timeout:5000})));
        if (stone.n===12 || stone.n===19) await shot('wall-'+stone.n,wall);
        if (stone.n===12) await shot('leaderboard');
        if (stone.n===16) await padShot('lyric',16);
        if (stone.n===19) await padShot('eye-groove',18);
      }
      match.leave(partner);
      await actor.waitForFunction(()=>padVoices.size===1 && firstTone===padVoices.get('pad:1')?.src);
      await tide(20000);
      for (const page of [actor,viewer])
        await page.waitForFunction(()=>{
          const key=raxSfx.obbySpeakers.flower;
          return key?.filter.frequency.value<650 && key.level.gain.value<.55;
        },null,{timeout:6000});
      if (capture) await viewer.waitForFunction(t=>raxDebug().tick>=t,match.tick+20);
      await shot('submerged',flowerView);
      await shot('wall-wet',wall);
      await shot('waterline',{x:2,y:3.8,z:4.6,yaw:-81,pitch:-6});
      const wet=stoneAt(STONES[0],match.obby,match.tick);
      assert.ok(wet.y<wet.water);
      // Render the actual held syllable twice in Chrome. Compare loudness
      // and the air above 2.5 kHz independently so a gain cut alone fails.
      const [clear,muffled]=await actor.evaluate(async positions=>{
        const {ObbySpeakers}=await import('./obby-speakers.mjs');
        return Promise.all(positions.map(async position=>{
          const audio=new OfflineAudioContext(2,24000,48000);
          const mix=audio.createGain(), highs=audio.createBiquadFilter(), channels=audio.createChannelMerger(2);
          highs.type='highpass';
          highs.frequency.value=2500;
          mix.connect(channels,0,0);
          mix.connect(highs).connect(channels,0,1);
          channels.connect(audio.destination);
          const speakers=new ObbySpeakers({audio,ready:true,positionedOutput:()=>mix});
          const src=audio.createBufferSource();
          src.buffer=firstTone.buffer;
          src.connect(speakers.firstKey(position).filter);
          src.start();
          const out=await audio.startRendering();
          return [0,1].map(i=>Math.sqrt(out.getChannelData(i).reduce((sum,x)=>sum+x*x,0)/out.length));
        }));
      },[stoneAt(STONES[0],{startedAt:start},match.tick),wet]);
      const attenuation=muffled.map((v,i)=>20*Math.log10(v/clear[i]));
      console.log('Flower attenuation in dB (full, treble)',attenuation.map(v=>v.toFixed(1)));
      assert.ok(muffled[0]>0 && attenuation[0]<-4 && attenuation[1]<attenuation[0]-6);
      await tide(60000);
      await actor.waitForFunction(()=>raxSfx.obbySpeakers.flower?.filter.frequency.value>18000,null,{timeout:6000});
      assert.ok(await actor.evaluate(()=>firstTone===padVoices.get('pad:1')?.src));
    }
    if (capture) await actor.evaluate(pos=>raxLook(pos),
      i ? {yaw:yaw+165,pitch:-42} : {yaw:yaw-123,pitch:-15});
    await shot(i?'summit':'first');
    // The actor's badge must still have only one mark after a partner's
    // tour. Fill it with the actor's own landings, including a backtrack.
    if (capture && !i) {
      let marks=1;
      for (const n of climb) {
        place(stoneAt(STONES[n-1],match.obby,match.tick));
        marks|=1<<(n-1);
        await Promise.all([actor,viewer].map(page=>page.waitForFunction(({n,seat,marks})=>
          padVoices.has('pad:'+n) && raxDebug().obby?.scores?.some(([s,b])=>s===seat && b===marks),
          {n,seat,marks},{timeout:5000})));
        if (n===4 || n===3 || n===19) {
          await actor.waitForFunction(t=>raxDebug().tick>=t,match.tick+HZ);
          await shot('badge-'+n);
        }
      }
    }
  }
  assert.ok(!await viewer.evaluate(()=>cues.some(c=>c==='summit' || c==='crown')));
  for (const page of [actor,viewer]) {
    const keys=await page.evaluate(()=>syllables.map(v=>v[0]));
    assert.deepEqual(keys,capture?[1,...climb,...climb,STONES.length]:[1,2,STONES.length]);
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
  assert.equal(await actor.evaluate(()=>cues.filter(c=>c==='summit' || c==='crown').length),1);
  assert.ok(!match.obby);
  const [{id:prizeId}]=match.loot;
  for (const page of [actor,viewer])
    await page.waitForFunction(({id,at})=>window.prize?.id===id && prize.popAt===at && prize.wearer<0,
      {id:prizeId,at:dropAt},{polling:25,timeout:4000});
  if (capture) {
    await viewer.waitForFunction(t=>raxDebug().tick>=t,dropAt+.21*WING_POP_TICKS,{polling:15});
    await viewer.screenshot({path:capture+'/wall-hole.png'});
    await viewer.waitForFunction(t=>raxDebug().tick>=t,dropAt+.48*WING_POP_TICKS,{polling:15});
    await shot('spit',{...approach(3.4),y:2.1,yaw,pitch:8});
  }
  await actor.waitForFunction(()=>prize.popAt==null && prize.wearer===-1);
  for (const page of [actor,viewer]) assert.equal(await page.evaluate(()=>cues.filter(c=>c==='prize').length),1);
  const bag=match.items.get(prizeId);
  assert.equal(bag.wearer,-1);
  assert.ok(!match.worn(seat,'wings'));
  if (capture) {
    await shot('wall-reset',{...approach(8.9),y:3.45,yaw,pitch:-29});
    await shot('prize',{...approach(3.6),y:1.7,yaw,pitch:-6});
    await viewer.emulateMedia({reducedMotion:'reduce'});
  }
  // Walk up to the quest drop. Crossing its pickup radius never equips it.
  place({...approach(6.05),y:0});
  await actor.evaluate(yaw=>raxLook({yaw,pitch:-22}),yaw);
  await actor.waitForFunction(hasHint,null,{timeout:7000});
  await actor.waitForFunction(t=>raxDebug().tick>t,match.tick+10);
  assert.equal(bag.wearer,-1);
  await shot('take');
  await press();
  for (const page of [actor,viewer])
    await page.waitForFunction(({id,seat,hp})=>prize.id===id && prize.wearer===seat && prize.hp===hp,
      {id:prizeId,seat,hp:WINGS.hp}, {timeout:6000});
  assert.equal(match.worn(seat,'wings')?.id,prizeId);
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
  for (const page of [actor,viewer]) {
    const {visited,scores,song}=await page.evaluate(()=>raxDebug().obby);
    assert.equal(song,undefined);
    await page.waitForFunction(()=>raxSfx.obbySpeakers.song==='imab' && raxSfx.obbySpeakers.notes.length===20);
    assert.equal(visited || 0,0);
    assert.equal(scores,undefined);
  }
  place(stoneAt(STONES[0],match.obby,match.tick));
  await actor.waitForFunction(()=>padVoices.has('pad:1'),null,{timeout:8000}).catch(async error=>{
    const state=await actor.evaluate(()=>({run:raxDebug().obby,rate:raxDebug().simulationRate,held:[...padVoices.keys()]}));
    throw Error('Replay landing '+JSON.stringify({state,room:match.snapshot().obby,foot:match.seats[seat].player.obbyRide}),{cause:error});
  });
  const spike = POOL_SPIKES.find(p=>Math.hypot(p.x,p.z)>5 && p.z>4);
  Object.assign(match.seats[seat].player,{x:spike.x,y:STONES[0].y+CFG.eyeHeight,z:spike.z,
    vx:0,vy:0,vz:0,onGround:false,obbyRide:undefined});
  await actor.waitForFunction(()=>!raxDebug().obby?.steps.length);
  await actor.waitForFunction(()=>padVoices.size===0,null,{timeout:8000});
  assert.equal(match.seats[seat].deaths,deaths+1);
  assert.ok(match.events.some(e=>e.type==='hit' && e.seat===seat && e.item==='spike'));
  assert.ok(match.events.some(e=>e.type==='gib' && e.seat===seat && e.item==='spike' && e.kind==='blast'));
  assert.equal(match.obby.startedAt,again);
  await shot('wall-released',wall);
  await actor.waitForFunction(timerVisible,true);
  const until=match.obby.until;
  for (const page of [actor,viewer])
    await page.waitForFunction(t=>raxDebug().obby?.until===t,until);
  for (const page of [actor,viewer])
    assert.deepEqual(await page.evaluate(()=>raxDebug().obby.scores),[[seat,1]],'a fall keeps the score');
  // The fall and both clients' acknowledgements already spent some of the
  // idle clock. Leave the warning and fold intact even with slow software GL.
  if (!capture) match.obby.until=Math.min(until,match.tick+6*HZ);
  else {
    // Run the full countdown in real time once both cameras have seen the fall.
    await actor.evaluate(()=>window.raxStatsPanel(true));
    for (const rate of [...DEBUG_RATES.slice(DEBUG_RATES.indexOf(.5)+1),1]) {
      await actor.keyboard.press('Shift+Backslash');
      await actor.waitForFunction(r=>raxDebug().simulationRate===r,rate);
    }
    await actor.evaluate(()=>window.raxStatsPanel(false));
  }
  await actor.waitForFunction(ticks=>raxDebug().obby && raxDebug().obby.until-raxDebug().tick<ticks,8*HZ,{timeout:75000}).catch(error=>{
    const {x,y,z,onGround,obbyRide,obbyGrip}=match.seats[seat].player;
    throw Error('Idle countdown '+JSON.stringify({until,now:match.tick,x,y,z,onGround,obbyRide,obbyGrip,run:match.snapshot().obby}),{cause:error});
  });
  await shot('warning');
  for (const page of [actor,viewer])
    await page.waitForFunction(()=>!raxDebug().obby,null,{timeout:20000});
  await actor.waitForFunction(timerVisible,false);
  await shot('reset');

  // The earlier film of the butterfly hatch slowed both clients to half speed.
  if (!capture) {
    await actor.evaluate(()=>window.raxStatsPanel(true));
    for (const rate of [...DEBUG_RATES.slice(DEBUG_RATES.indexOf(.5)+1),1]) {
      await actor.keyboard.press('Shift+Backslash');
      await actor.waitForFunction(r=>raxDebug().simulationRate===r,rate);
    }
    await actor.evaluate(()=>window.raxStatsPanel(false));
  }
  const fireYaw=FIRE_BUTTON.bearing*180/Math.PI;
  const beach={x:10.05*Math.sin(FIRE_BUTTON.bearing),z:10.05*Math.cos(FIRE_BUTTON.bearing),y:0};
  // The Shift chords for the film clock can also trigger Duck's triple
  // tap. Start this course on our feet.
  const player=match.seats[seat].player;
  for (const k of ['prone','proneT','limp','layout','layoutT','postureWindow']) delete player[k];
  place(beach);
  await actor.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)<.5,beach);
  await actor.evaluate(yaw=>raxLook({yaw,pitch:-12}),fireYaw);
  await actor.waitForFunction(hasHint);
  await shot('campfire');
  const profiles=await actor.evaluate(async()=>{
    const {fireScore,flameBlobs}=await import('./torch.mjs');
    const {kidlispWall}=await import('./kidlisp-wall.mjs');
    const flame=await kidlispWall(null,{source:fireScore,width:24,height:32,logical:32});
    return Array.from({length:12},()=>{
      flame.sim();
      const blobs=flameBlobs(flame.step());
      return [blobs.length,blobs.at(-1)?.x];
    });
  });
  assert.ok(profiles.every(([n])=>n>=8) && new Set(profiles.map(([,x])=>x)).size>1);
  await press();
  for (const page of [actor,viewer])
    await page.waitForFunction(()=>raxDebug().obby?.song==='fire' && raxSfx.obbySpeakers.song==='fire' &&
      raxSfx.obbySpeakers.notes.length===32);
  const fire=match.obby, end=stonesFor(fire).at(-1);
  const guide=id=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id===id);
  const lookAt=async (stone,turn=0)=>{
    const at=stoneAt(stone,fire,match.tick), p=match.seats[seat].player;
    await actor.evaluate(yaw=>raxLook({yaw,pitch:-15}),Math.atan2(at.x-p.x,at.z-p.z)*180/Math.PI+turn);
  };
  const finger=touch && await actor.context().newCDPSession(actor);
  const steer=async down=>{
    if (finger) {
      const drag=(type,y)=>finger.send('Input.dispatchTouchEvent',{type,touchPoints:y ? [{x:56,y}] : []});
      if (!down) return drag('touchEnd');
      await drag('touchStart',350);
      return drag('touchMove',290);
    }
    if (process.env.OBBY_INPUT==='pad') return actor.evaluate(down=>window.steer(down),down);
    return actor.keyboard[down?'down':'up']('KeyW');
  };
  const steerTo=async n=>{
    await steer(true);
    try {
      await actor.waitForFunction(([who,k])=>raxDebug().obby?.steps.some(([i,n,t])=>i===who && n===k && t!=null),
        [seat,n],{timeout:8000});
    } catch (cause) {
      const {player,yaw,pitch,heldControls,obby}=await actor.evaluate(()=>raxDebug());
      throw Error('Steering to '+n+' '+JSON.stringify({player,yaw,pitch,heldControls,obby,room:match.snapshot().obby}),{cause});
    } finally { await steer(false); }
  };
  await lookAt(stonesFor(fire)[0]);
  await actor.waitForFunction(guide,'campfire-pad');
  await steerTo(1);
  for (const page of [actor,viewer])
    await page.waitForFunction(who=>raxDebug().obby?.lifts?.[1]?.pilot===who,seat);
  await lookAt(stonesFor(fire)[1],160);
  await actor.waitForFunction(guide,'campfire-pad-edge');
  if (touch) {
    const brake=await actor.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='brake'));
    assert.ok(brake);
    await actor.touchscreen.tap(brake.x+brake.w/2,brake.y+brake.h/2);
  } else await actor.keyboard.press('Space');
  await actor.waitForTimeout(1000);
  assert.equal(match.seats[seat].player.obbyRide[0],1);
  await lookAt(stonesFor(fire)[1]);
  await actor.waitForFunction(guide,'campfire-pad');
  await shot('steer');
  await steerTo(2);
  await viewer.waitForFunction(who=>raxDebug().obby?.lifts?.[2]?.pilot===who,seat);
  await actor.waitForFunction(start=>raxDebug().tick>start+420,fire.startedAt);
  // Freeze the deck at the test clock while placing the last foot.
  const at=stoneAt(end,fire,match.tick), prev=stoneAt(stonesFor(fire).at(-2),fire,match.tick);
  place(prev);
  await actor.waitForFunction(seat=>raxDebug().obby?.steps.some(([i,n,t])=>i===seat && n===31 && t!=null),seat);
  await actor.evaluate(yaw=>raxLook({yaw,pitch:-6}),Math.atan2(at.x-prev.x,at.z-prev.z)*180/Math.PI);
  await shot('approach-fire');
  await actor.waitForFunction(guide,'campfire-pad');
  await steerTo(32);
  for (const page of [actor,viewer]) await page.waitForFunction(i=>window.torch?.holder===i,seat,{timeout:8000});
  assert.equal(await actor.evaluate(guide,'campfire-pad'),false);
  if (touch) {
    const buttons=await actor.evaluate(()=>raxDebug().touchButtons.map(b=>b.name));
    assert.ok(buttons.includes('drop'));
    assert.ok(!buttons.some(name=>['jump','brake','duck'].includes(name)));
  }
  await shot('torch');
  await actor.waitForFunction(()=>Math.hypot(raxDebug().player.x,raxDebug().player.z)<8,null,{timeout:16000});
  assert.equal(match.held(seat).kind,'torch');
  await shot('home');
  await shot('home-side',{x:-1,y:5.4,z:-2,yaw:-150,pitch:-6});
  assert.deepEqual(errors,[]);
  console.log('OBBY shared summit, wall drop, manual pickup, replay, spike death, idle reset, Sad Campfire and torch flight passed in Chrome with',process.env.OBBY_INPUT || 'F');
}

if (import.meta.main) await playObby();
