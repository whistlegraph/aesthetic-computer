// Block both return paths while jumping. Then let only a real WebRTC
// pad message through for a neighbour. Lose the next one and verify
// recovery over the socket, even if the delayed packet comes back.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as wait } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { CFG, STAGE } from '../world.mjs';
import { Obby, STONES, stoneAt } from '../obby.mjs';

const app=createRaxServer({guests:true,debugClock:'film',movementRTC:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  const gpu=channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser=await chromium.launch({channel,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',...gpu]});
  const page=await browser.newPage({viewport:{width:288,height:180}});
  const errors=[];
  page.on('pageerror',error=>errors.push(error.message));
  await page.addInitScript(()=>{
    if (window!==window.top) return;
    window.acTOKEN='tester';
    localStorage.setItem('ac:fps-hud','1');
    localStorage.setItem('rax:debug-until',String(Date.now()+180000));
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1&grain=0&lens=0&fovea=0');
  const until=(fn,arg)=>page.waitForFunction(fn,arg,{polling:25,timeout:20000});
  await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().seat>=0 && window.raxMovement?.().open,
    null,{timeout:45000,polling:100}).catch(async error=>{
    console.error('Movement',await page.evaluate(()=>window.raxMovement?.()),errors);
    throw error;
  });
  const seat=await page.evaluate(async()=>{
    await raxSfx.wake();
    await raxSfx.obbySpeakers.prepare();
    if (!raxSfx.ready || !raxSfx.obbySpeakers.bank) throw Error('No instrument');
    window.events=[];
    window.lifts=[];
    const {PadPlayback}=await import('./obby-playback.mjs');
    const predicted=PadPlayback.prototype.predict;
    let contact;
    PadPlayback.prototype.predict=function(...args) {
      contact=performance.now();
      const down=raxSfx.obbySpeakers.holding(1);
      try { return predicted.apply(this,args); } finally {
        if (down && !raxSfx.obbySpeakers.holding(1)) {
          const voice=raxSfx.obbySpeakers.voices.get(1);
          lifts.push({ms:performance.now()-contact,released:voice?.released,
            forward:voice?.src.buffer===raxSfx.obbySpeakers.notes[0].buffer});
        }
        if (!down && raxSfx.obbySpeakers.holding(1)) window.strikeSpring=this.run.springs?.[1];
        contact=null;
      }
    };
    const cue=raxSfx.obby.bind(raxSfx);
    raxSfx.obby=(type,p,n,...args)=>{
      const at=performance.now();
      const context=raxSfx.audio.currentTime;
      cue(type,p,n,...args);
      const start=raxSfx.obbySpeakers.voices.get(n)?.start;
      events.push({type,n,at,fromContact:contact==null?null:at-contact,
        scheduledMs:(start-context)*1000,tick:raxDebug().tick});
    };
    return raxDebug().seat;
  });
  const room=app.rooms.get(STAGE), {match}=room;
  const socket=[...room.clients].find(([,i])=>i===seat)[0], peer=socket.movementPeer;
  const ordered=socket.send.bind(socket), datagram=peer.send, snapshot=peer.snapshot;
  let block=false, padsOnly=false, socketOnly=false, delayed;
  const messages=[];
  socket.send=(text,...args)=>{
    if (block && text.startsWith('{"type":"snapshot"')) return;
    return ordered(text,...args);
  };
  peer.snapshot=text=>{ if (!block && !socketOnly) snapshot(text); };
  peer.send=text=>{
    if (typeof text!=='string') { if (!block) datagram(text); return; }
    const row=JSON.parse(text);
    if (row.pads) messages.push({tick:row.tick,server:match.tick,bytes:Buffer.byteLength(text),hits:row.pads.hits});
    if (socketOnly && row.pads) { delayed=text; return; }
    if (!block || (padsOnly && row.pads)) datagram(text);
  };
  match.lastWash=null;
  match.now=()=>Date.UTC(2026,11,13);
  match.obby=new Obby(match.tick-400);
  const place=(i,n)=>{
    const {x,y,z}=stoneAt(STONES[n-1],match.obby,match.tick+1);
    Object.assign(match.seats[i].player,{x,y:y+CFG.eyeHeight,z,skyEntry:false,onGround:true,obbyRide:undefined,vx:0,vy:0,vz:0});
  };
  place(seat,1);
  // One rider at the centre settles ten centimetres below the empty pad.
  await until(y=>raxSfx.obbySpeakers.holding(1) && raxDebug().obby?.springs?.[1]?.[1]===1 &&
    Math.abs(raxDebug().player.y-y)<.02,STONES[0].y+CFG.eyeHeight-.10).catch(async error=>{
      console.error('First',match.snapshot().obby,await page.evaluate(()=>({player:raxDebug().player,
        obby:raxDebug().obby,events,held:raxSfx.obbySpeakers.holding(1)})),errors);
      throw error;
    });
  await until(()=>raxSfx.audio.currentTime-raxSfx.obbySpeakers.voices.get(1)?.start>.35);
  await page.evaluate(()=>{events.length=0;window.strikeSpring=null;});
  block=true;
  await page.keyboard.press('Space');
  await until(()=>events.some(e=>e.type==='land' && e.n===1)).catch(async error=>{
    console.error('While blocked',await page.evaluate(()=>({events,lifts,player:raxDebug().player,
      pending:raxDebug().pending,active:raxSfx.obbySpeakers.holding(1)})),messages.slice(-3));
    throw error;
  });
  const lifts=await page.evaluate(()=>window.lifts);
  assert.equal(lifts.length,1);
  assert.ok(lifts[0].forward && lifts[0].released,'the predicted jump lets the word finish without holding the key');
  const hit=await page.evaluate(()=>events.find(e=>e.type==='land'));
  const predicted=await page.evaluate(()=>window.strikeSpring);
  assert.ok(predicted?.[1]===1 && predicted[7]>0,'the landing compresses the pad before the room can answer');
  assert.ok(hit.fromContact!=null,'attack originated inside local movement');
  assert.ok(hit.fromContact<1000/60,'cue requested in the contact frame');
  await wait(300);
  const lead=await page.evaluate(at=>performance.now()-at,hit.at);
  const beforeAck=match.tick;
  block=false;
  await until(t=>raxDebug().tick>t && raxSfx.obbySpeakers.holding(1),beforeAck);
  assert.deepEqual(await page.evaluate(()=>events.map(e=>e.type)),['land']);
  assert.ok(messages.some(m=>m.tick>hit.tick && m.hits?.some(([i,n])=>i===seat && n===1)));
  console.log('Local jump',hit,'ms before lifting snapshot block',Math.round(lead));

  const partner=match.join();
  block=padsOnly=true;
  place(partner,2);
  await until(()=>events.some(e=>e.type==='land' && e.n===2)).catch(async error=>{
    console.error('Remote',JSON.stringify({messages,partner,ready:peer.ready(),steps:match.snapshot().obby?.steps,errors,
      client:await page.evaluate(()=>({events,movement:raxMovement(),player:raxDebug().player,
        tick:raxDebug().tick,held:raxSfx.obbySpeakers.holding(2)}))}));
    throw error;
  });
  const remote=await page.evaluate(()=>events.find(e=>e.n===2));
  const packet=messages.find(m=>m.hits?.some(([i,n])=>i===partner && n===2));
  assert.ok(packet && packet.tick>remote.tick && packet.tick===packet.server && packet.bytes<=1150);
  assert.equal(remote.fromContact,null);
  assert.ok(await page.evaluate(()=>raxSfx.obbySpeakers.holding(2)));
  block=false;
  await until(t=>raxDebug().tick>t && raxDebug().obby?.steps.length===2,packet.tick);
  assert.deepEqual(await page.evaluate(()=>events.map(e=>[e.type,e.n])),[['land',1],['land',2]]);
  console.log('Neighbour over WebRTC',packet,'ordered tick at attack',remote.tick);
  socketOnly=true;
  place(partner,3);
  await until(()=>raxSfx.obbySpeakers.holding(3));
  assert.ok(JSON.parse(delayed).pads.hits.some(([i,n])=>i===partner && n===3));
  socketOnly=false;
  place(partner,4);
  await until(()=>raxSfx.obbySpeakers.holding(4));
  datagram(delayed);
  await until(t=>raxDebug().tick>t+6,match.tick);
  assert.deepEqual(await page.evaluate(()=>events.map(e=>[e.type,e.n])),[['land',1],['land',2],['land',3],['land',4]]);
  assert.deepEqual(await page.evaluate(()=>[3,4].map(n=>raxSfx.obbySpeakers.holding(n))),[false,true]);
  console.log('Lost pad recovered over WebSocket, late copy ignored');
  const pulses=await page.evaluate(async()=>{
    const {kick,setRumble,rumbling}=await import('./rumble.mjs');
    const log=[], saved=rumbling();
    const pad={vibrationActuator:{playEffect:async(type,options)=>log.push({type,...options})}};
    Object.defineProperty(navigator,'getGamepads',{configurable:true,value:()=>[pad]});
    try {
      setRumble(true);
      kick.pad(1,.8);
      kick.pad(.28,.8);
      setRumble(false);
      kick.pad(1,1);
    } finally {
      setRumble(saved);
      delete navigator.getGamepads;
    }
    return log;
  });
  assert.equal(pulses.length,2);
  assert.ok(pulses.every(p=>p.type==='dual-rumble' && p.duration<80));
  assert.ok(pulses[0].strongMagnitude>pulses[1].strongMagnitude);
  assert.ok(pulses[0].weakMagnitude<pulses[1].weakMagnitude);
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
}
