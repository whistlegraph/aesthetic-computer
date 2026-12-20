// Drive two independent clients across the court and listen through their
// actual Web Audio graphs. Keep the tide off the path for the whole walk.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,CFG} from '../world.mjs';
import {tide} from '../bowl-ship.mjs';

const realNow=Date.now;
const offset=(102-tide(realNow()/1000).age)*1000;
Date.now=()=>realNow()+offset;
const app=createRaxServer({guests:true,listHandles:async()=>['walker','listener'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
const errors=[];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({args:['--disable-webgl','--disable-background-timer-throttling',
    '--disable-renderer-backgrounding','--disable-backgrounding-occluded-windows',
    '--autoplay-policy=no-user-gesture-required','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const open=async (name,z)=>{
    const p=await browser.newPage({viewport:{width:700,height:425}});
    p.on('pageerror',e=>errors.push(e.message));
    await p.addInitScript(name=>{
      window.acTOKEN=name;
      Object.defineProperty(navigator,'gpu',{value:undefined});
    },name);
    await p.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
    await p.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().orbitMix===0);
    const seat=await p.evaluate(()=>raxDebug().seat);
    const body=app.rooms.get(STAGE).match.seats[seat].player;
    Object.assign(body,{x:-3,y:CFG.eyeHeight,z,vy:0,vx:0,vz:0,yaw:0,skyEntry:false,onGround:true});
    await p.evaluate(async()=>{
      rax.look({yaw:0,pitch:-36});
      await raxSfx.wake();
      window.heard=[];
      const ring=raxSfx.stone.bind(raxSfx);
      raxSfx.stone=(c,strength,local)=>{
        ring(c,strength,local);
        heard.push({id:c.id,step:c.step,local,count:raxSfx.stoneNotes?.size});
      };
    });
    return p;
  };
  const pair=await Promise.all([open('walker',5.6),open('listener',-5.6)]);
  const recent=()=>Promise.all(pair.map(p=>p.evaluate(()=>heard.splice(0))));
  const walk=async key=>{
    await Promise.all(pair.map(p=>p.keyboard.down(key)));
    await delay(880);
    await Promise.all(pair.map(p=>p.keyboard.up(key)));
    await delay(750);
    return recent();
  };
  await delay(1100);
  await recent();
  const out=await walk('KeyD');
  await delay(750);
  assert.deepEqual(await recent(),[[],[]],'standing still does not repeat');
  const back=await walk('KeyA');
  const same=(a,b)=>a.id===b.id && a.step===b.step;
  for (const i of [0,1]) {
    for (const events of [out,back]) {
      const own=events[i].filter(e=>e.local);
      const heard=events[1-i].filter(e=>!e.local);
      assert.ok(own.length>=2 && heard.length>=2);
      assert.ok(own.every(e=>e.count>0 && e.count<=9));
      assert.ok(own.some(note=>heard.some(e=>same(e,note))),'the other player hears the same key');
    }
    assert.ok(out[i].some(note=>note.local && back[i].some(e=>e.local && same(e,note))),'retracing a melody');
  }
  await Promise.all(pair.map(p=>p.waitForFunction(()=>raxSfx.stoneNotes?.size===0,null,{timeout:5000})));
  assert.deepEqual(errors,[]);
  console.log('Both players heard each other, stood still quietly, retraced their notes and released every voice.');
} finally {
  Date.now=realNow;
  await browser?.close();
  await app.close();
}
