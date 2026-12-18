// RAX_CHROME_CHANNEL=chrome node rax/test/no-paint-browser.mjs
// The two players use real sockets, controls and cartridge sandboxes.
// Only their identities and the time of the tide are supplied by the test.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdir,mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';
import {paintPads,onPaintPad,paintApproach,lastFrame} from '../no-paint.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-nopaint-'));
const app=createRaxServer({stateDir,guests:false,listHandles:async()=>['rose','ice'],resolveHandleColors:async()=>null,
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const capture=process.env.ART_CAPTURE,errors=[],players=[];
const report=p=>p.evaluate(()=>{
  const d=window.raxDebug?.(), game=document.getElementById('game');
  return {seat:d?.seat,room:d?.room,player:d?.player,origin:d?.origin,angles:[d?.yaw,d?.pitch],
    backend:game?.raxStats?.backend,wall:d?.noPaint,screen:d?.focus};
});
const snap=async(p,tag)=>{
  if(capture) await p.screenshot({path:join(capture,'communal-'+tag+'.png')});
};
const aim=async(p,id)=>{
  const result=await p.evaluate(id=>rax.look(id),id);
  assert.ok(result.ok,result.error);
  await p.waitForFunction(action=>raxDebug().noPaint?.aim===action,id.slice(6),{timeout:4500});
};
const choice=async(p,n)=>p.waitForFunction(n=>raxDebug().noPaint?.turn===n,n,{timeout:6000});
async function still(p) {
  await p.waitForFunction(last=>{
    const s=raxDebug().noPaint;
    return s?.frame===last && s.settled;
  },lastFrame,{timeout:12000});
  await delay(200);
  return (await report(p)).wall;
}
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const url='http://127.0.0.1:'+app.server.address().port+'/~nopaint?debug&grain=0&lens=0&gl=1&fovea=0';
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL||undefined,
    args:['--disable-background-timer-throttling','--disable-renderer-backgrounding','--enable-unsafe-swiftshader']});
  if(capture) await mkdir(capture,{recursive:true});
  async function enter(name,hasTouch=false) {
    const viewport=hasTouch ? {width:390,height:744} : {width:1120,height:700};
    const p=await browser.newPage({viewport,hasTouch});
    players.push(p);
    p.on('pageerror',e=>{errors.push(e.message);console.error(e.stack?.slice(0,380))});
    p.on('console',m=>{if(/Oskie panel|No Paint/i.test(m.text())) errors.push(m.text().slice(0,180))});
    p.on('response',r=>{if(r.status()>=400) console.log('resource',r.status(),new URL(r.url()).pathname.slice(0,110))});
    await p.addInitScript(token=>{window.acTOKEN=token},name);
    await p.goto(url);
    await p.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.x!=null,null,{timeout:15000});
    const m=app.rooms.get(STAGE).match;
    m.lastWash=null;
    m.now=()=>Date.UTC(2026,11,13);
    const spot=paintApproach((await report(p)).seat,hasTouch);
    await p.waitForFunction(({x,z})=>{
      const d=raxDebug(),b=d.player;
      return b && Math.hypot(b.x-x,b.z-z)<.65 && d.noPaint?.settled;
    },spot,{timeout:18000});
    await delay(650);
    console.log('at wall',name,await report(p));
    return p;
  }
  const a=await enter('rose'),opening=await still(a);
  assert.equal(opening.turn,0);
  await snap(a,'approach');
  await delay(450);
  assert.equal((await report(a)).wall.draws,opening.draws,'still wall sent extra frames');
  await aim(a,'paint-paint');
  await snap(a,'paint');
  await a.keyboard.press('KeyF');
  await choice(a,1);
  assert.equal((await report(a)).wall.kept,1);
  await snap(a,'accepted');
  const b=await enter('ice',true);
  const [seen,joined]=await Promise.all([still(a),still(b)]);
  assert.equal(seen.checksum,joined.checksum,'joining player saw another picture');
  assert.notEqual(opening.checksum,seen.checksum);
  await snap(b,'touch');
  // Tap No on the bank without changing the arrival camera.
  await b.touchscreen.tap(131,454);
  await Promise.all([choice(a,2),choice(b,2)]);
  assert.equal((await report(a)).wall.kept,1);
  await delay(850);
  await Promise.all([aim(a,'paint-paint'),aim(b,'paint-no')]);
  await Promise.all([a.keyboard.press('KeyF'),b.keyboard.press('KeyF')]);
  await Promise.all([choice(a,3),choice(b,3)]);
  await delay(700);
  const third=await report(a);
  assert.equal(third.wall.turn,3);
  console.log('simultaneous',third.wall);
  await a.mouse.click(560,350);
  await Promise.all([choice(a,4),choice(b,4)]);
  await delay(650);
  const landed=await a.evaluate(()=>rax.walkTo('paint-paint'));
  console.log('walk',landed);
  await delay(400);
  const before=await report(a);
  console.log('at button',before.player);
  await snap(a,'at-button');
  assert.ok(onPaintPad(paintPads[1],before.player.x,before.player.z));
  assert.equal(before.wall.turn,4,'walking tripped a button');
  await a.keyboard.press('Space',{delay:125});
  await Promise.all([choice(a,5),choice(b,5)]);
  await snap(b,'land');
  await delay(800);
  const [end,peer]=await Promise.all([still(a),still(b)]);
  assert.equal(end.turn,5,'holding down a button repeated');
  assert.equal(end.kept,third.wall.kept+2);
  assert.equal(end.checksum,peer.checksum);
  await b.evaluate(async()=>{
    const pad={id:'Xbox Controller',connected:true,index:0,mapping:'standard',
      buttons:Array.from({length:17},()=>({pressed:false,value:0})),axes:[0,0,0,0]};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad],configurable:true});
    const tick=()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
    await tick();
    pad.buttons[7]={pressed:true,value:1};
    await new Promise(resolve=>setTimeout(resolve,750));
    pad.buttons[7]={pressed:false,value:0};
    await tick();
  });
  await Promise.all([choice(a,6),choice(b,6)]);
  await b.evaluate(()=>rax.look({yaw:146,pitch:-3}));
  await b.waitForFunction(()=>raxDebug().noPaint?.frame>160,null,{timeout:6000});
  const spinning=await report(b);
  await snap(b,'spin');
  await delay(480);
  const later=await report(b);
  assert.equal(later.wall.turn,6,'holding RT repeated');
  assert.notEqual(later.wall.checksum,spinning.wall.checksum,'Spin stalled');
  await a.keyboard.press('KeyF');
  await Promise.all([choice(a,7),choice(b,7)]);
  const [accepted,watched]=await Promise.all([still(a),still(b)]);
  assert.equal(accepted.kept,end.kept+1);
  assert.equal(accepted.checksum,watched.checksum);
  const guest=await browser.newPage({viewport:{width:820,height:640}});
  players.push(guest);
  guest.on('pageerror',e=>errors.push(e.message));
  await guest.goto(url);
  await guest.waitForFunction(()=>window.raxDebug?.().guestMode==='nopaint' && raxDebug().watchOnly);
  const watching=await still(guest);
  assert.equal(watching.checksum,accepted.checksum,'spectator missed the finished mark');
  assert.equal((await report(guest)).seat,-1);
  await snap(guest,'spectator');
  console.log('Spectator joined at',watching.turn,watching.checksum);
  assert.deepEqual(errors,[]);
  console.log('No Paint wall passed',accepted,watched);
} catch(e) {
  for(const [i,p] of players.entries()) {
    console.log('failed',i,await report(p).catch(()=>null));
    await snap(p,'failed-'+i).catch(()=>{});
  }
  throw e;
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
