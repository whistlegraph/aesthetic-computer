import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {GIB_ROOM} from '../partitions.mjs';
import {shopPose} from '../gib-place.mjs';
import {gate,showroom,tables} from '../midlife.mjs';
import {LOOK} from '../controller.mjs';
const app=createRaxServer({guests:true,listHandles:async()=>[],prefix:'/rax'});
await app.ready;
app.server.listen(0,'127.0.0.1');
await once(app.server,'listening');
const browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu','--disable-background-timer-throttling','--enable-unsafe-swiftshader',
  ...(process.platform==='linux'?['--use-angle=gl','--ignore-gpu-blocklist']:[])]});
try {
  const page=await browser.newPage({viewport:{width:520,height:320}});
  const errors=[];
  page.on('pageerror',e=>{if(!errors.length) console.log(e.message); errors.push(e.message)});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/rax/?debug&gl');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  await page.locator('#game').click();
  await page.locator('#game').evaluate(async canvas=>{
    if(document.pointerLockElement===canvas) return;
    try { await canvas.requestPointerLock(); }
    catch(error) {
      // Same headless Chrome fallback as pool-panel-browser. Only emulate
      // the lock. Mouse deltas still go through the game and the socket.
      if(error.name!=='WrongDocumentError') throw error;
      let locked=null;
      const set=value=>{ locked=value; document.dispatchEvent(new Event('pointerlockchange')); };
      Object.defineProperty(document,'pointerLockElement',{get:()=>locked});
      document.exitPointerLock=()=>set(null);
      canvas.requestPointerLock=async()=>set(canvas);
      await canvas.requestPointerLock();
    }
  });
  await page.evaluate(()=>{
    window.chimes=0;
    const s=window.raxSfx, play=s.midlifeChime.bind(s);
    s.midlifeChime=()=>{window.chimes++;play()};
  });
  const room=[...app.rooms.values()].find(r=>r.match.seats.some(s=>s?.player));
  room.match.now=()=>Date.UTC(2026,11,13);
  const seat=room.match.seats.find(s=>s?.player);
  const member=[...room.sessions.values()].find(m=>m.seat===seat.player.seat);
  const current=()=>member.room.match.seats[member.seat];
  const state=()=>{
    const s=current();
    return member.room.key===GIB_ROOM
      ? {...shopPose(s.player),forward:s.last.fwd||0,vertical:s.last.buttons & 2 ? -1 : 0}
      : s.player.midlife;
  };
  const wait=async test=>{
    for(let i=0;i<400 && !test();i++) await delay(50);
    assert.ok(test(),JSON.stringify([state(),seat.player.life,seat.last?.fwd,errors[0]]));
  };
  const shot=async name=>{if (process.env.MIDLIFE_CAPTURE) await page.screenshot({path:process.env.MIDLIFE_CAPTURE+'/'+name+'.png'})};
  const fall=()=>Object.assign(seat.player,{x:0,z:-21,y:8,vx:0,vy:0,vz:0,onGround:false,skyEntry:false,pitch:0});
  await delay(1600);
  const life=seat.player.life;
  fall();
  await wait(()=>state()?.elapsed>=0);
  await delay(1200);
  await shot('depth');
  await page.waitForFunction(()=>!!document.pointerLockElement);
  await page.mouse.move(310,120,{steps:3});
  await wait(()=>state()?.yaw>180 && state()?.pitch>0);
  await wait(()=>state()?.y < -3);
  await shot('warning');
  await wait(()=>seat.player.life===life+1);
  assert.equal(await page.evaluate(()=>window.chimes),1);
  await delay(1600);
  fall();
  await wait(()=>state()?.pitch===0 && state().yaw===0);
  // Hold forward the whole way but miss the opening to the right.
  await page.keyboard.down('d');
  await page.keyboard.down('w');
  await wait(()=>state()?.x>3);
  await page.keyboard.up('d');
  await wait(()=>state()?.z>gate.z-.6 && state().forward===1);
  await wait(()=>seat.player.life===life+2);
  await page.keyboard.up('w');
  assert.equal(await page.evaluate(()=>window.chimes),2);
  await delay(1600);
  fall();
  await wait(()=>state()?.pitch===0 && state().yaw===0);
  // Cross before the deadline. The arrow stroke must not turn the eye.
  await page.keyboard.down('ArrowUp');
  await wait(()=>state()?.z > 1);
  assert.ok(Math.abs(state().pitch)<.1 && Math.abs(state().yaw)<.1);
  await wait(()=>member.room.key===GIB_ROOM && state().z>gate.z+3);
  assert.ok(current().player.alive && !current().player.midlife);
  await page.keyboard.up('ArrowUp');
  await wait(()=>state()?.forward===0);
  const entered=state().z;
  await page.keyboard.down('s');
  await wait(()=>state()?.z < entered-.5);
  await page.keyboard.up('s');
  await page.keyboard.down('Space');
  await wait(()=>state()?.y > .3);
  await page.keyboard.up('Space');
  await page.keyboard.down('c');
  await wait(()=>state()?.vertical===-1 && state().y < .1);
  await page.keyboard.up('c');
  await wait(()=>state()?.vertical===0);
  const rest=state().z;
  await delay(4300);
  assert.equal(state()?.z,rest);
  await shot('hall');
  // A locked pointer can keep turning beyond the edge of the viewport.
  await page.evaluate(dx=>{
    for(let i=0;i<10;i++) document.dispatchEvent(new MouseEvent('mousemove',{movementX:dx}));
  },18/LOOK.mouse);
  await wait(()=>Math.abs(state()?.yaw-180)<.5);
  await page.keyboard.down('w');
  await wait(()=>state()?.z<gate.z+.55);
  await delay(350);
  assert.equal(state()?.phase,'hall','the entrance closes behind the player');
  await page.keyboard.up('w');
  await page.evaluate(dx=>{
    for(let i=0;i<10;i++) document.dispatchEvent(new MouseEvent('mousemove',{movementX:dx}));
  },18/LOOK.mouse);
  await wait(()=>Math.abs((state()?.yaw+180)%360-180)<.5);
  await page.keyboard.down('w');
  for(const table of tables) {
    await wait(()=>state()?.z>table.z);
    assert.equal(state().phase,'hall');
  }
  await wait(()=>state()?.z>showroom.exit.z-4.5);
  await shot('exit');
  await wait(()=>state()?.phase==='pull' && state().y < -2);
  assert.equal(current().player.life,life+2);
  assert.equal(member.room.key,room.key);
  await shot('pull');
  await page.waitForFunction(()=>window.raxLens?.crossing>0, null, {timeout:3500});
  await shot('blend');
  await wait(()=>current().player.life===life+3);
  await page.keyboard.up('w');
  assert.equal(await page.evaluate(()=>window.chimes),2);
  assert.deepEqual(errors,[]);
  console.log('Idle and off-target forward misses, one chime per miss, mouse look, reverse, jump, rest, all tables and the far exit passed.');
} catch(error) {
  console.error(error);
  throw error;
} finally {await browser.close();await app.close();}
