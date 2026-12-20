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
import {SEA_PERIOD,voyage,waterSurface} from '../bowl-ship.mjs';
import {paintPads,paintScreen,onPaintPad,canReachPad,paintApproach,lastFrame} from '../no-paint.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-nopaint-'));
const app=createRaxServer({stateDir,guests:false,listHandles:async()=>['rose','ice'],resolveHandleColors:async()=>null,
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const capture=process.env.ART_CAPTURE,errors=[],players=[];
const report=p=>p.evaluate(()=>{
  const d=window.raxDebug?.(), game=document.getElementById('game');
  return {seat:d?.seat,room:d?.room,player:d?.player,origin:d?.origin,angles:[d?.yaw,d?.pitch],
    backend:game?.raxStats?.backend,wall:d?.noPaint,screen:d?.focus,dock:d?.dock,
    frame:game?.raxStats?.screenFrame,grid:game?.raxStats?.grid,tide:game?.raxStats?.wash?.age};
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
// Listen to each decision on its way into the ordinary Rax mix. A counter
// alone would also pass with a muted oscillator or a frozen audio context.
function listen() {
  const mix=window.raxSfx, voice=mix.voice.bind(mix);
  window.paintNotes=[];
  mix.voice=(hz,duration,options={})=>{
    if (options.type!=='sine' || ![246.94,659.25].includes(hz) || ![.065,.095].includes(duration))
      return voice(hz,duration,options);
    const meter=mix.audio.createAnalyser();
    meter.fftSize=32768;
    meter.connect(mix.output);
    const note={hz,source:options.place?.id || 'screen'};
    paintNotes.push(note);
    voice(hz,duration,{...options,bus:meter});
    setTimeout(()=>{
      const pcm=new Float32Array(meter.fftSize);
      meter.getFloatTimeDomainData(pcm);
      note.peak=pcm.reduce((peak,n)=>Math.max(peak,Math.abs(n)),0);
      meter.disconnect();
    },180);
  };
}
async function heard(p,expected) {
  await p.waitForFunction(n=>paintNotes.length>=n && paintNotes.every(note=>note.peak!=null),
    expected.length,{timeout:3000});
  const notes=await p.evaluate(()=>paintNotes);
  console.log('No Paint audio',notes);
  assert.deepEqual(notes.map(n=>[n.hz,n.source]),expected);
  assert.ok(notes.every(n=>n.peak>.001 && n.peak<1),'audible, unclipped choice tones');
}
const focused=p=>p.waitForFunction(()=>{
  const d=raxDebug();
  return d.dock?.id==='panel:no-paint' && d.dock.t===1 && d.inside?.id==='no-paint' &&
    !d.noPaint?.sleeping && document.getElementById('game').raxStats?.screenFrame;
},null,{timeout:15000});
async function point(p,x,y) {
  const {frame:f,grid:g}=await report(p), {width,height}=p.viewportSize();
  assert.ok(f.x>=0 && f.y>=0 && f.x+f.w<=g.width && f.y+f.h<=g.height);
  assert.ok(Math.abs(f.w/f.h-paintScreen.fw/paintScreen.fh)<.01);
  return [(f.x+f.w*x)*width/g.width,(f.y+f.h*y)*height/g.height];
}
async function leave(p) {
  await p.keyboard.press('Escape');
  await p.waitForFunction(()=>!raxDebug().dock);
}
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
  const hardware=process.platform==='linux' && process.env.RAX_CHROME_CHANNEL && !process.env.RAX_ASK_SOFTWARE_GL;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL||undefined,
    args:['--disable-background-timer-throttling','--disable-renderer-backgrounding','--enable-unsafe-swiftshader',
      ...(hardware ? ['--enable-gpu','--use-angle=gl'] : [])]});
  if(capture) await mkdir(capture,{recursive:true});
  async function enter(name,hasTouch=false) {
    const viewport=hasTouch ? {width:390,height:744} : {width:1120,height:700};
    const p=await browser.newPage({viewport,hasTouch});
    players.push(p);
    p.on('pageerror',e=>{errors.push(e.message);console.error(e.stack?.slice(0,380))});
    p.on('console',m=>{if(/Oskie panel|No Paint/i.test(m.text())) errors.push(m.text().slice(0,180))});
    p.on('response',r=>{if(r.status()>=400) console.log('resource',r.status(),new URL(r.url()).pathname.slice(0,110))});
    await p.addInitScript(({token,density})=>{
      window.acTOKEN=token;
      if (window===top) sessionStorage.setItem('ac-density',density);
    },{token:name,density:hardware?'2':'4'});
    await p.goto(url);
    await p.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.x!=null,null,{timeout:15000});
    const m=app.rooms.get(STAGE).match;
    m.now=()=>Date.UTC(2026,11,13)+(SEA_PERIOD+95)*1000;
    m.washAshore(0,m.now()/1000);
    await focused(p);
    await p.waitForFunction(()=>raxDebug().noPaint?.settled,null,{timeout:18000});
    await delay(350);
    const state=await report(p), body=m.seats[state.seat].player;
    const spot=paintApproach(state.seat,hasTouch);
    // A player can coast a little after focus. Both choices must remain in reach.
    assert.ok(Math.hypot(body.x-spot.x,body.z-spot.z)<1,'missed the approach');
    assert.ok(paintPads.every(pad=>canReachPad(body,pad)),'focused outside reach');
    await p.evaluate(listen);
    console.log('at wall',name,state);
    return p;
  }
  const a=await enter('rose'),opening=await still(a);
  assert.equal(opening.turn,0);
  const screens=await a.evaluate(()=>rax.state().nearby.filter(t=>t.name.startsWith('No Paint')));
  assert.deepEqual(screens.map(t=>[t.kind,t.id]),[['screen','no-paint']]);
  await snap(a,'focus');
  await delay(450);
  assert.equal((await report(a)).wall.draws,opening.draws,'still wall sent extra frames');
  // Bring the tide up under the player. F should enter the picture from
  // the water without voting, and the same swimmer can keep the first mark.
  await leave(a);
  const match=app.rooms.get(STAGE).match, seat=await a.evaluate(()=>raxDebug().seat);
  // On this pass the full bowl tilts toward the painting.
  match.now=()=>Date.UTC(2026,11,13)+(6*SEA_PERIOD+27)*1000;
  const {x,z}=match.seats[seat].player;
  const level=waterSurface(voyage(match.now()/1000),x,z);
  await a.waitForFunction(level=>raxDebug().player.y>level+.4,level,{timeout:6000});
  assert.ok(match.seats[seat].player.swimming);
  await a.evaluate(()=>rax.look('no-paint'));
  await a.waitForFunction(()=>raxDebug().focus==='panel:no-paint');
  await a.keyboard.press('KeyF');
  await focused(a);
  assert.equal((await report(a)).wall.turn,opening.turn,'focus made a choice');
  await snap(a,'swimming');
  await a.keyboard.press('ArrowRight');
  await a.waitForFunction(()=>raxDebug().noPaint.aim==='paint');
  await snap(a,'paint');
  await a.keyboard.press('Enter');
  await choice(a,1);
  assert.ok(match.seats[seat].player.swimming);
  assert.equal((await report(a)).wall.kept,1);
  await heard(a,[[659.25,'screen']]);
  await snap(a,'accepted');
  const b=await enter('ice',true);
  const [seen,joined]=await Promise.all([still(a),still(b)]);
  assert.equal(seen.checksum,joined.checksum,'joining player saw another picture');
  assert.notEqual(opening.checksum,seen.checksum);
  await snap(b,'touch');
  const exit=await b.evaluate(()=>raxDebug().touchButtons.find(t=>t.name==='back'));
  await b.touchscreen.tap(exit.x+exit.w/2,exit.y+exit.h/2);
  await b.waitForFunction(()=>!raxDebug().dock,null,{timeout:4500});
  await b.evaluate(()=>rax.look('no-paint'));
  await b.waitForFunction(()=>raxDebug().focus==='panel:no-paint',null,{timeout:4500});
  await b.touchscreen.tap(b.viewportSize().width/2,b.viewportSize().height/2);
  await focused(b);
  assert.equal((await report(b)).wall.turn,1,'touching the picture made a decision');
  // A finger presses the left side of the same glass in portrait.
  await b.touchscreen.tap(...await point(b,.25,.87));
  await Promise.all([choice(a,2),choice(b,2)]);
  assert.equal((await report(a)).wall.kept,1);
  await heard(b,[[246.94,'screen']]);
  await delay(850);
  await Promise.all([a.keyboard.press('KeyP'),b.keyboard.press('KeyN')]);
  await Promise.all([choice(a,3),choice(b,3)]);
  await delay(700);
  const third=await report(a);
  assert.equal(third.wall.turn,3);
  await heard(a,[[659.25,'screen'],[246.94,'screen'],[third.wall.action==='paint'?659.25:246.94,'screen']]);
  console.log('simultaneous',third.wall);
  await a.mouse.click(...await point(a,.75,.87));
  await Promise.all([choice(a,4),choice(b,4)]);
  await delay(650);
  await leave(a);
  await snap(a,'approach');
  await a.evaluate(()=>rax.look('no-paint'));
  await a.waitForFunction(()=>raxDebug().focus==='panel:no-paint');
  await a.mouse.click(a.viewportSize().width/2,a.viewportSize().height/2);
  await focused(a);
  await a.mouse.click(...await point(a,.5,.5));
  await leave(a);
  await a.evaluate(()=>rax.look('no-paint'));
  await a.waitForFunction(()=>raxDebug().focus==='panel:no-paint');
  await a.keyboard.press('KeyF');
  await focused(a);
  assert.equal((await report(a)).wall.turn,4,'focusing made a decision');
  await leave(a);
  // Walk onto the lip for the jump, closer than the usual Use distance.
  const landed=await a.evaluate(()=>rax.walkTo('paint-paint',{within:.95}));
  assert.ok(landed.arrived,landed.error);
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
  await aim(a,'paint-paint');
  await b.evaluate(async()=>{
    const pad={id:'Xbox Controller',connected:true,index:0,mapping:'standard',
      buttons:Array.from({length:17},()=>({pressed:false,value:0})),axes:[0,0,0,0]};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad],configurable:true});
    const tick=()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
    await tick();
    pad.buttons[14]={pressed:true,value:1};
    await tick();
    pad.buttons[14]={pressed:false,value:0};
    await tick();
    pad.buttons[7]={pressed:true,value:1};
    await new Promise(resolve=>setTimeout(resolve,750));
    pad.buttons[7]={pressed:false,value:0};
    await tick();
  });
  await Promise.all([choice(a,6),choice(b,6)]);
  await focused(b);
  await b.waitForFunction(()=>raxDebug().noPaint?.frame>160,null,{timeout:6000});
  const spinning=await report(b);
  await snap(b,'spin');
  await delay(480);
  const later=await report(b);
  assert.equal(later.wall.turn,6,'holding RT repeated');
  assert.notEqual(later.wall.checksum,spinning.wall.checksum,'Spin stalled');
  await b.evaluate(async()=>{
    const pad=navigator.getGamepads()[0];
    pad.buttons[8]={pressed:true,value:1};
    await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
    pad.buttons[8]={pressed:false,value:0};
  });
  await b.waitForFunction(()=>!raxDebug().dock,null,{timeout:4500});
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
  await guest.waitForFunction(()=>raxDebug().mirroredScreen?.id==='panel:no-paint');
  assert.ok(await guest.evaluate(()=>!raxDebug().dock && !raxDebug().inside));
  const watching=await still(guest);
  assert.equal(watching.sleeping,false);
  assert.equal(watching.checksum,accepted.checksum,'spectator missed the finished mark');
  assert.equal((await report(guest)).seat,-1);
  const pointer=guest.locator('body > img[src="./precise.svg"]');
  assert.equal(await pointer.isVisible(),false,'an idle spectator has a crosshair on the painting');
  await snap(guest,'spectator');
  await guest.mouse.move(120,180);
  await pointer.waitFor({state:'visible',timeout:3000});
  await guest.mouse.click(...await point(guest,.75,.87));
  await guest.waitForFunction(()=>raxDebug().guestMode!=='nopaint' && !raxDebug().mirroredScreen);
  assert.equal((await report(a)).wall.turn,7,'spectator made a choice');
  console.log('Spectator joined at',watching.turn,watching.checksum);
  // The jumper still stands in front of the centre of the smaller glass.
  // F uses the wall under the crosshair, even when the avatar is nearer.
  await b.waitForFunction(()=>raxDebug().noPaint?.sleeping,null,{timeout:35000});
  await b.evaluate(async()=>{
    rax.look('no-paint');
    await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
  });
  await b.keyboard.press('KeyF');
  await focused(b);
  assert.equal((await report(b)).wall.turn,7,'waking the sleeping wall made a choice');
  // A and B choose immediately, even if the other button was highlighted.
  // Outside the dock, the same notes come from the actual wall buttons.
  for (const p of [a,b]) await p.evaluate(()=>{ paintNotes.length=0; });
  await b.keyboard.press('ArrowRight');
  for (const [button,turn,action] of [[1,8,'no'],[0,9,'paint']]) {
    await b.evaluate(i=>{navigator.getGamepads()[0].buttons[i]={pressed:true,value:1};},button);
    await Promise.all([choice(a,turn),choice(b,turn)]);
    await delay(650);
    await b.evaluate(i=>{navigator.getGamepads()[0].buttons[i]={pressed:false,value:0};},button);
    const result=(await report(b)).wall;
    assert.equal(result.turn,turn,'holding a face button repeated');
    assert.equal(result.action,action);
  }
  await b.keyboard.down('KeyN');
  await choice(b,10);
  await delay(500);
  await b.keyboard.down('KeyN');
  await b.keyboard.up('KeyN');
  await delay(150);
  assert.equal((await report(b)).wall.turn,10,'a repeated key made another choice');
  await b.keyboard.press('KeyP');
  await Promise.all([choice(a,11),choice(b,11)]);
  const tones=[246.94,659.25,246.94,659.25];
  await heard(b,tones.map(hz=>[hz,'screen']));
  await heard(a,tones.map(hz=>[hz,hz===246.94 ? 'paint-no':'paint-paint']));
  assert.deepEqual(errors,[]);
  console.log('No Paint passed',{turn:(await report(b)).wall.turn,sharedChecksum:accepted.checksum});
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
