// RAX_CHROME_CHANNEL=chrome RAX_FULL_RACE=1 node rax/test/drift-carts-browser.mjs
// Two independent players with their own Rax sockets and one observer.
import {chromium} from 'playwright';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {createRaxServer} from '../server.mjs';
import {faceStone} from './stone-player.mjs';
import {OSKIE_PANEL} from '../bowl-walk.mjs';

const names=['redcart','bluecart','marshal'];
const app=createRaxServer({
  guests:false, listHandles:async()=>names, resolveHandleColors:async()=>null,
  verifyIdentity:async token=>names.includes(token) && {handle:token,sub:'test:'+token},
});
let browser;
const players=[], errors=[];
const photo=(page,label)=>process.env.ART_CAPTURE &&
  page.screenshot({path:process.env.ART_CAPTURE+'.'+label+'.png'});
const read=p=>p.evaluate(()=>raxOskie().drift);
async function enter(base,name,path,viewport) {
  const p=await browser.newPage({viewport,hasTouch:true});
  p.on('pageerror',e=>errors.push(e.message));
  p.on('console',m=>{if(m.text().startsWith('Oskie panel:'))errors.push(m.text());});
  p.on('response',r=>{if(r.url().includes('drift') && r.status()>=400)errors.push('HTTP '+r.status());});
  await p.addInitScript(name=>{
    if(window!==top || location.protocol!=='http:')return;
    window.acTOKEN=name;
    sessionStorage.setItem('ac-density','2');
  },name);
  await p.goto(base+path+'?debug&gl=1',{waitUntil:'domcontentloaded'});
  return p;
}
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,args:[
    '--autoplay-policy=no-user-gesture-required','--enable-unsafe-swiftshader','--enable-gpu','--use-angle=gl',
    '--ignore-gpu-blocklist','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1',
  ]});
  const viewer=await enter(base,names[2],'/',{width:1200,height:740});
  await faceStone(app,viewer,OSKIE_PANEL);
  for(let i=0;i<2;i++) {
    const page=await enter(base,names[i],'/~drift-carts',{width:880,height:660});
    players.push(page);
    await page.waitForFunction(i=>window.raxDebug?.().dock?.t===1 &&
      raxOskie().drift.panels[i].focused && raxOskie().drift.panels[i].loaded,i,{timeout:18000});
    await photo(page,'entry-'+i);
    // A brief press must claim the seat even if it lands between steps.
    await page.keyboard.press('ArrowUp');
    await page.waitForFunction(i=>raxOskie().drift.seats[i]===raxDebug().seat,i,{timeout:5500});
    if(!i) {
      await viewer.waitForFunction(()=>raxOskie().drift.panels[0].loaded && !raxOskie().drift.panels[1].loaded);
      await photo(viewer,'bank');
      await page.waitForTimeout(460);
      assert.equal((await read(page)).mode,'wait');
    }
    await page.keyboard.down('ArrowUp');
  }
  const [a,b]=players;
  await Promise.all([...players,viewer].map(p=>
    p.waitForFunction(()=>raxOskie().drift.mode==='race' && raxOskie().drift.frame>140)));
  const seats=await Promise.all(players.map(p=>p.evaluate(()=>raxDebug().seat)));
  assert.deepEqual((await read(viewer)).seats,seats);
  const frames=(await read(viewer)).panels.map(p=>p.frames);
  assert.ok(frames.some(n=>n>5));
  assert.equal((await read(viewer)).panels.filter(p=>p.loaded).length,1);
  await Promise.all(players.map((p,i)=>photo(p,'driving-'+i)));
  await photo(viewer,'driving');
  await Promise.all([a.keyboard.down('ArrowRight'),b.keyboard.down('ArrowLeft')]);
  await a.waitForFunction(()=>raxOskie().drift.cars.every(c=>c.crashes>0),null,{timeout:5000});
  await Promise.all([a.keyboard.up('ArrowRight'),b.keyboard.up('ArrowLeft')]);
  await photo(viewer,'crash');
  await b.waitForFunction(()=>raxOskie().drift.cars.every(c=>c.crashes>0),null,{timeout:5000});
  console.log('Synchronized start and crash',{seats,frames});
  if(process.env.RAX_FULL_RACE) {
    await Promise.all(players.map(p=>p.waitForFunction(()=>raxOskie().drift.mode==='podium' &&
      raxOskie().drift.frame>=90,null,{timeout:133000})));
    const finish=await Promise.all(players.map(async p=>{
      const {winner,cars}=await read(p);
      return {winner,times:cars.map(c=>c.time)};
    }));
    assert.deepEqual(finish[0],finish[1]);
    assert.ok(finish[0].winner>=0 && finish[0].times.every(n=>n>0));
    console.log('Both finish clocks',finish[0]);
    await photo(viewer,'finish');
    await Promise.all(players.map(p=>p.keyboard.up('ArrowUp')));
    await a.waitForTimeout(370);
    await a.keyboard.press('ArrowUp');
    await a.waitForFunction(()=>raxOskie().drift.mode==='wait' && raxOskie().drift.ready===1);
    await b.keyboard.press('ArrowUp');
    await a.waitForFunction(()=>raxOskie().drift.mode==='count');
  }
  await b.keyboard.press('Escape');
  await a.waitForFunction(()=>raxOskie().drift.mode==='wait' && raxOskie().drift.seats[1]===-1,null,{timeout:4000});
  assert.deepEqual((await read(a)).seats,[seats[0],-1]);
  console.log('Second driver left, returned to grid');
  await a.keyboard.press('Escape');
  await viewer.waitForFunction(()=>raxOskie().drift.seats.every(n=>n===-1));
  // Both land before anyone claims the first screen. A held control
  // must reach the second screen, then let go when the driver lifts.
  for(const touch of [false,true]) {
    const controls=[];
    for(const p of players) {
      if(touch)await p.setViewportSize({width:390,height:812});
      await p.goto(base+'/~drift-carts?debug&gl=1',{waitUntil:'domcontentloaded'});
      await p.waitForFunction(()=>window.raxDebug?.().dock?.t===1 &&
        raxOskie().drift.panels[0].focused && raxOskie().drift.panels[0].loaded);
      if(!touch) {
        controls.push(down=>down?p.keyboard.down('ArrowUp'):p.keyboard.up('ArrowUp'));
        continue;
      }
      const point=await p.evaluate(()=>{
        const c=document.querySelector('#game'), {screenFrame:f,grid}=c.raxStats;
        const r=c.getBoundingClientRect();
        return {x:r.left+(f.x+f.w*.5)*r.width/grid.width,y:r.top+(f.y+f.h*.5)*r.height/grid.height};
      });
      const cdp=await p.context().newCDPSession(p);
      controls.push(down=>cdp.send('Input.dispatchTouchEvent',{
        type:down?'touchStart':'touchEnd',touchPoints:down?[point]:[],
      }));
    }
    await Promise.all(controls.map(drive=>drive(true)));
    await a.waitForFunction(()=>raxOskie().drift.cars.every(c=>c.v>20),null,{timeout:11000});
    const occupying=await Promise.all(players.map(p=>p.evaluate(()=>
      raxOskie().drift.panels.findIndex(c=>c.focused))));
    assert.deepEqual(occupying.sort(),[0,1]);
    await Promise.all(controls.map(drive=>drive(false)));
    await b.waitForFunction(()=>raxOskie().drift.mode==='race' &&
      raxOskie().drift.cars.every(c=>c.v<14),null,{timeout:4500});
    await Promise.all(players.map(p=>p.keyboard.press('Escape')));
    await viewer.waitForFunction(()=>raxOskie().drift.seats.every(n=>n===-1));
    console.log('Simultaneous starts, steering seats and release',touch?'touch':'keys');
  }
  assert.deepEqual(errors,[]);
} catch(error) {
  console.error(errors);
  for(const [i,p] of players.entries()) {
    console.error(i,await read(p).catch(()=>null));
    await photo(p,'error-'+i);
  }
  throw error;
} finally {
  await browser?.close();
  await app.close();
}
