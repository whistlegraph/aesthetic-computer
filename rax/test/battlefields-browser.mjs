// node rax/test/battlefields-browser.mjs
// Two real clients meet by name, cube and the Raxbowl chat commands.
// Set ART_CAPTURE to save views.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { RACK_RETURN_SECONDS } from '../armory.mjs';
import { FOUNDRY, SILT } from '../partitions.mjs';
import { CFG, HOME_ROOM, HZ, bodyBox } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-fields-'));
const app = createRaxServer({guests:true,stateDir,listHandles:async()=>[],
  defaultBowlMode:'focused-bowl',resolveHandleColors:async()=>null,steamListed:async()=>false});
const capture = process.env.ART_CAPTURE, errors = [];
const gl = !!process.env.RAX_GL;
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port;
  if (capture) await mkdir(capture,{recursive:true});
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,
    args:gl ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : ['--disable-webgl']});
  const sent=[];
  // Revisiting a PvP court resumes loose guns from the previous session.
  // The first player's rack can stay empty for a full return interval.
  const arrive = (page,key)=>page.waitForFunction(key=>{
    const s=window.rax?.state();
    return s?.connected && s.room===key && s.you.seated && (key==='origin' || s.you.holding);
  },key,{timeout:18000+([FOUNDRY.key,SILT.key].includes(key) ? 1000*RACK_RETURN_SECONDS : 0)});
  const open = async (part,address) => {
    const page = await browser.newPage({viewport:{width:960,height:540}});
    page.setDefaultTimeout(18000);
    page.on('pageerror',e=>errors.push(e.message));
    page.on('websocket',ws=>ws.on('framesent',({payload})=>{
      if (typeof payload==='string' && payload.includes('"type":"say"')) sent.push(payload);
    }));
    page.on('console',m=>{
      if (/stopped drawing|is not defined|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0,200));
    });
    await page.route('**/*',r=>r.request().url().startsWith(base+'/') ? r.continue() : r.abort());
    await page.goto(base+'/~'+address+'?debug'+(gl ? '&gl=1&fovea=0' : ''));
    await arrive(page,part.key);
    if (part.key!==HOME_ROOM) {
      const {cube,place} = await page.evaluate(()=>window.rax.state());
      assert.deepEqual(cube,part.cube);
      assert.ok(place.toLowerCase().startsWith(part.name));
    }
    if (gl) {
      await page.waitForFunction(()=>document.querySelector('#game').raxStats?.backend);
      assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.backend),'webgl2');
    }
    return page;
  };
  for (const part of [FOUNDRY,SILT]) {
    const steel = part===FOUNDRY;
    const page = await open(part,part.name);
    const peer = await open(part,part.address);
    const match = app.rooms.get(part.key).match;
    const body = seat => match.seats[seat]?.player;
    const until = async (message,check) => {
      for (let i=0;i<250;i++) {
        if (check()) return;
        await delay(32);
      }
      assert.fail(part.name+' '+message);
    };
    const snap = async tag => {
      if (capture) await page.screenshot({path:join(capture,part.name+'-'+tag+'.png')});
    };
    const look = (yaw,pitch=0) => page.evaluate(at=>window.rax.look(at),{yaw,pitch});
    // Pick the test sight line on the server. All actions come over the socket.
    const stand = (seat,x,z,floor) => Object.assign(body(seat),
      {x,z,y:floor+CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true});
    await page.bringToFront();
    await page.waitForFunction(()=>window.rax.state().nearby.some(o=>o.kind==='person'));
    assert.equal(match.seats.filter(Boolean).length,2);
    assert.equal(!!match.held(0).rocket,steel);
    await snap('spawn');
    const x = steel ? 0 : 4.3, floor = steel ? 0 : 3, z = steel ? -5 : -7;
    stand(0,x,z,floor);
    stand(1,x,4,floor);
    await look(0);
    await page.waitForFunction(z=>Math.abs(window.rax.state().you.z-z)<.05,z);
    await until('aim at the other player',()=>Math.abs(body(0).yaw%360)<.2 && Math.abs(body(0).pitch)<.2);
    await snap('crossing');
    await page.keyboard.press('KeyF');
    await until('shoot through the opening',()=>match.seats[0].kills===1);
    if (steel) {
      stand(0,0,0,0);
      await page.waitForFunction(()=>Math.abs(window.rax.state().you.z)<.05);
      await page.keyboard.down('Space');
      await until('take off from the mat',()=>body(0).y>6);
      await page.keyboard.up('Space');
      await page.waitForFunction(()=>window.rax.state().you.y>6);
    } else {
      await page.keyboard.down('KeyW');
      await until('pass the tiled gate',()=>body(0).z>1);
      await page.keyboard.up('KeyW');
      assert.ok(body(0).onGround && body(0).y>4.5);
      stand(0,-11,0,0);
      await look(90);
      await page.waitForFunction(()=>window.rax.state().you.x < -10);
      await snap('canal');
      await page.keyboard.down('KeyW');
      await until('cross beneath the causeways',()=>body(0).x>10);
      await page.keyboard.up('KeyW');
      assert.ok(body(0).y<2);
    }
    console.log(part.name,'joined by both addresses, fired and traversed');
    await peer.context().close();
    await page.context().close();
  }
  // One player enters through the bowl, another follows a direct link.
  const first=await open({key:HOME_ROOM},'origin');
  async function type(command) {
    await first.bringToFront();
    await first.keyboard.press('KeyT');
    await first.keyboard.type(command);
    await first.keyboard.press('Enter');
  }
  async function go(command,key) {
    await type(command);
    await arrive(first,key);
  }
  await type('/maps');
  for (const part of [FOUNDRY,SILT]) {
    const steel=part===FOUNDRY, key=part.name+'-zombies';
    await go('/'+part.name,part.key);
    assert.equal(await first.evaluate(()=>window.rax.state().survival),undefined);
    if (steel) await go('/bowl',HOME_ROOM);
    await go('/zombies',key);
    const peer=await open({name:part.name,key,cube:null},steel ? 'zombies' : key);
    const m=app.rooms.get(key).match, w=m.survival;
    const player=seat=>m.seats[seat].player;
    assert.equal(m.count,2);
    await first.bringToFront();
    for(const page of [first,peer]) {
      await page.waitForFunction(()=>window.rax.state().survival?.phase==='fight');
      assert.ok(await page.evaluate(()=>window.rax.state().nearby.some(t=>t.kind==='zombie')));
      assert.equal(await page.evaluate(()=>window.rax.state().nearby.some(t=>t.kind==='gate')),false);
    }
    // Stop a single walker for one attack. Shoot it through a teammate
    // close enough to the impact to also catch any friendly splash.
    const x=steel ? 0 : 4.3, y=CFG.eyeHeight+(steel ? 0 : 3);
    for (const seat of [0,1])
      Object.assign(player(seat),{x,y,z:seat===0 ? -5 : 2,vx:0,vy:0,vz:0,onGround:true});
    const z=w.foes[0];
    w.foes=[z];
    Object.assign(z,{x,y,z:3,yaw:180,wind:{start:m.tick,end:m.tick+10*HZ,seat:1,life:player(1).life}});
    z.box=bodyBox(z);
    await first.evaluate(()=>window.rax.look({yaw:0,pitch:0}));
    await first.waitForFunction(()=>{
      const s=window.rax.state();
      return Math.abs(s.you.z+5)<.05 && s.survival.left===1 && Math.abs(s.you.pitch)<.1;
    });
    await delay(250);
    if (capture) await first.screenshot({path:join(capture,part.name+'-team.png')});
    if (steel) await first.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
    await first.keyboard.press('KeyF');
    for(const page of [first,peer]) await page.waitForFunction(()=>{
      const s=window.rax.state().survival;
      return s?.kills===1 && s.phase==='break' && s.left===0 && s.space===2;
    });
    if (steel) {
      await first.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='rocket-hit'));
      if (capture) await first.screenshot({path:join(capture,'foundry-impact.png')});
    }
    assert.equal(player(1).health,100);
    assert.equal(m.seats[0].kills,1);
    assert.ok(!m.events.some(e=>e.type==='hit' && e.seat===1));
    // Allow for a cold page load during the break. Furnishing the late
    // arrival's room must not put the original wall back for either player.
    w.until=m.tick+60*HZ;
    await peer.context().close();
    const late=await open({name:part.name,key,cube:null},key);
    const gate=w.field.gates.find(g=>g.wave===2);
    for (const page of [first,late]) {
      const gates=await page.evaluate(()=>window.rax.state().nearby.filter(t=>t.kind==='gate'));
      assert.deepEqual(gates.map(g=>g.name),[gate.name,gate.name]);
    }
    assert.equal(m.slab.space,2);
    await first.bringToFront();
    Object.assign(player(0),{x:gate.x,y:gate.floor+CFG.eyeHeight,z:gate.z-3,vx:0,vy:0,vz:0,onGround:true});
    await first.evaluate(()=>window.rax.look({yaw:0,pitch:0}));
    await first.waitForFunction(z=>Math.abs(window.rax.state().you.z-z)<.1,gate.z-3);
    if (capture) await first.screenshot({path:join(capture,part.name+'-open.png')});
    await first.keyboard.down('KeyW');
    await first.waitForFunction(z=>window.rax.state().you.z>z+1,gate.z);
    await first.keyboard.up('KeyW');
    for (let n=0;n<100 && player(0).z<=gate.z;n++) await delay(20);
    assert.ok(player(0).z>gate.z);
    await late.context().close();
    await go('/bowl',HOME_ROOM);
    console.log(part.name,'co-op travel, team fire, shared score, room unlock, late entry and return to Raxbowl');
  }
  await go('/zombies silt','silt-zombies');
  await go('/bowl',HOME_ROOM);
  await first.context().close();
  assert.deepEqual(sent,[],'local directions were sent to public chat');
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
