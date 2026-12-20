// RAX_CHROME_CHANNEL=chrome node rax/test/rail-arcade-browser.mjs
// Six real opaque cartridges and player sockets. A seventh browser client
// renders the whole Rax pool. Measure the viewer, excluding loading time.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE, PROTOCOL} from '../world.mjs';
import {OSKIE_PANEL} from '../bowl-walk.mjs';
import {rides,fresh,targets} from '../pieces/rail-rules.mjs';
import {jukebox} from '../rail-bank.mjs';
import {faceStone,gameGlass} from './stone-player.mjs';
import {probeGarden} from './oskie-probe.mjs';

const handles=['plaque','omelet','dryer','toad','stamp','tractor'];
const app=createRaxServer({
  guests:false, listHandles:async()=>['gardener',...handles], resolveHandleColors:async()=>null,
  verifyIdentity:async token=>{
    const handle=token==='garden-test' ? 'gardener' : handles.find(h=>token==='test-'+h);
    return handle && {handle,sub:'test:'+handle};
  },
});

// Same panel, opaque player, controls and socket protocol as the pool. These
// six players can ignore each other's previews and skip drawing six arenas.
async function players({stage,protocol,handles}) {
  const {railArcade}=await import('/rail-arcade.mjs');
  const {createPanels}=await import('/panel.mjs');
  const {fresh,targets,tick}=await import('/pieces/rail-rules.mjs');
  const sound=()=>({ready:false});
  window.seats=await Promise.all(handles.map(async (handle,i)=>{
    const ws=new WebSocket('ws://'+location.host+'/play?account=1&room='+stage+'&protocol='+protocol);
    const panels=createPanels();
    const send=data=>{
      ws.send(JSON.stringify({...data,in:stage}));
      if (data.type==='rail-pulse') {
        while (g.frame<data.frame) {
          const shot=data.shots.find(s=>s[0]===g.frame+1);
          if (shot) [g.x,g.y]=shot.slice(1);
          tick(g,!!shot);
        }
      }
      return true;
    };
    const arcade=railArcade({panels,send,sound});
    const panel=arcade.panels[i], {slug}=panel.ride;
    const g=fresh(slug);
    let result,videoFrames=0;
    await new Promise((resolve,reject)=>{
      ws.onmessage=({data})=>{
        if (!data.startsWith('{"type":"')) return;
        const msg=JSON.parse(data);
        if (msg.type==='welcome') send({type:'account',accessToken:'test-'+handle});
        if (msg.type==='role' && msg.seat>=0) resolve();
        if (msg.type==='gate') reject(Error('Not seated '+handle));
        if (msg.type==='oskie-frame') videoFrames++;
        if (msg.type==='rail-result') result=msg;
        if (msg.type==='rail-boards' || msg.slug===slug) arcade.receive(msg);
      };
      ws.onerror=reject;
      setTimeout(()=>reject(Error('No seat for '+handle)),10000);
    });
    send({type:'oskie-watch',fps:i===0 ? 60 : 10});
    let focused=-Infinity,held=false;
    const status=()=>({...arcade.stats()[i],result,videoFrames});
    return {status,play(now){
      // Skip two seconds of lens updates on one stone. Its active shot
      // stream should keep the ride through the ordinary 1.5 s lens timeout.
      const skipLens=slug==='ghost-post' && g.frame>=60 && g.frame<180;
      if (now-focused>=400 && !skipLens) {
        send({type:'screen-focus',id:'panel:'+panel.id,zoom:1,peekX:0,peekY:0});
        focused=now;
      }
      const {mode,clock}=status();
      if (window.shoot && mode==='ready') panel.act('touch',128,223,'touch');
      if (mode==='ride') {
        const list=targets(g,clock+1);
        const d=list.find(d=>d.age>=28 && !d.skull && !d.selected && d.open!==false &&
          (slug!=='sock-hop' || list.filter(x=>x.pattern===d.pattern).length===2));
        if (d) panel.act(held?'draw':'touch',d.x,d.y,'touch');
        else if (panel.pen.down) panel.act('lift',128,220,'touch');
        held=!!d;
      } else if (mode!=='ready' && panel.pen.down) panel.act('lift',128,220,'touch');
      arcade.tick(now,panel,null,null);
      for (const p of panels.list) p.step();
    }};
  }));
  const loop=now=>{
    for (const s of seats) s.play(now);
    requestAnimationFrame(loop);
  };
  requestAnimationFrame(loop);
}

async function sample(page,ms) {
  return page.evaluate(ms=>new Promise(resolve=>{
    const canvas=document.querySelector('#game'), frames=[], work=[], before=raxOskie();
    const start=performance.now(), bytes=window.railBytes;
    let last=start;
    function measure() {
      const now=performance.now(), stats=canvas.raxStats;
      frames.push(now-last); last=now; work.push(stats.cpuMs);
      if (now-start<ms) return requestAnimationFrame(measure);
      const after=raxOskie(), seconds=(now-start)/1000;
      const rate=n=>Math.round(10*n/seconds)/10;
      const delta=key=>after.rails.map((s,i)=>s[key]-before.rails[i][key]);
      const p=(v,k)=>Math.round(10*v.sort((a,b)=>a-b)[Math.floor(k*v.length)])/10;
      resolve({render:stats.backend,grid:stats.grid,fps:rate(after.draws-before.draws),
        frameP50:p(frames,.5),frameP95:p(frames,.95),workP50:p(work,.5),workP95:p(work,.95),
        bytesPerSecond:rate(window.railBytes-bytes),previews:delta('previews'),
        uploads:after.uploads-before.uploads});
    }
    requestAnimationFrame(measure);
  }),ms);
}

let browser,viewer,hosts;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  const cpu=process.env.RAX_TEST_CPU==='1';
  browser=await chromium.launch({channel,args:[cpu ? '--disable-webgl' : '--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
    ...(channel && process.platform==='linux'?['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']:[]),
    '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const errors=[];
  viewer=await browser.newPage({viewport:cpu ? {width:640,height:360} : {width:1280,height:720}});
  hosts=await browser.newPage();
  for (const p of [viewer,hosts]) {
    p.on('pageerror',e=>{errors.push(e.message);console.error(e.stack?.slice(0,350));});
    p.on('console',m=>{if(m.text().startsWith('Oskie panel:')) errors.push(m.text());});
  }
  const shot=async title=>{
    if (process.env.ART_CAPTURE) await viewer.screenshot({path:process.env.ART_CAPTURE+'.'+title+'.png'});
  };
  await viewer.addInitScript(probeGarden);
  await viewer.addInitScript(()=>{
    if (window!==top) return;
    window.railBytes=window.videoFrames=0;
    window.WebSocket=class extends WebSocket {
      constructor(...args) {
        super(...args);
        this.addEventListener('message',({data})=>{
          if (typeof data!=='string') return;
          if (data.startsWith('{"type":"rail-')) window.railBytes+=data.length;
          if (data.startsWith('{"type":"oskie-frame"')) window.videoFrames++;
        });
      }
    };
  });
  await viewer.goto(base+(cpu ? '/?debug&grain=0&lens=0' : '/?debug&gl=1'));
  await faceStone(app,viewer,OSKIE_PANEL);
  await viewer.waitForFunction(()=>raxOskie().sleeping);
  await hosts.addInitScript(probeGarden);
  await hosts.goto(base+'/health');
  await hosts.evaluate(players,{stage:STAGE,protocol:PROTOCOL,handles});
  await hosts.waitForFunction(()=>window.gameFrames>=6 && document.querySelectorAll('iframe').length===6);
  await viewer.waitForFunction(()=>raxOskie().rails.some(s=>s.id===raxOskie().id && s.frames));
  assert.equal(await viewer.evaluate(()=>raxOskie().sleeping),false);
  const choose=async title=>{
    const current=await viewer.evaluate(()=>raxOskie().slug);
    const count=(jukebox.indexOf(title)-jukebox.indexOf(current)+jukebox.length)%jukebox.length;
    for(let i=0;i<count;i++) await viewer.keyboard.press(']');
    await viewer.waitForFunction(slug=>raxOskie().slug===slug,title);
  };
  await viewer.waitForTimeout(1000);
  const idle=await sample(viewer,4000);
  console.log('Idle',JSON.stringify(idle));
  assert.ok(!idle.uploads && idle.previews.every(n=>n===0));
  await shot('idle');
  await hosts.evaluate(()=>{window.shoot=true;});
  await viewer.waitForFunction(()=>raxOskie().rails.every(s=>s.remote && s.mode==='ride'),null,{timeout:8000});
  await viewer.waitForTimeout(800);
  await shot('playing');
  const active=await sample(viewer,12000);
  console.log('Six rides',JSON.stringify(active));
  assert.equal(active.previews.filter(n=>n>0).length,1,'only the occupied glass redraws');
  assert.ok(active.uploads>0 && active.uploads<=126);
  assert.ok(active.bytesPerSecond>0 && active.bytesPerSecond<24000);
  await shot('middle');
  assert.ok(await hosts.evaluate(()=>seats.every(s=>!s.status().videoFrames)));
  // Turn toward the opposite bank. Scores keep advancing without drawing
  // the one picture that is now behind the viewer.
  await faceStone(app,viewer,{x:0,y:2,z:0,yaw:48});
  await viewer.waitForFunction(()=>raxOskie().rails.every(s=>!s.previewHz));
  const away=await sample(viewer,900);
  console.log('Facing away',JSON.stringify(away));
  assert.ok(!away.uploads && away.previews.every(n=>n===0));
  assert.ok(away.bytesPerSecond>0);
  // Keep all six running while the viewer plays and shares the original
  // .oskie stone. The seventh game still uses the regular picture stream.
  await faceStone(app,viewer,OSKIE_PANEL);
  await viewer.waitForFunction(()=>raxDebug().focus==='panel:'+raxOskie().id);
  await viewer.keyboard.press('f');
  await viewer.waitForFunction(()=>raxDebug().dock?.t===1);
  await choose('cop');
  await viewer.waitForFunction(()=>raxDebug().dock?.t===1 && raxDebug().inside?.id==='oskie-panel');
  await viewer.keyboard.down('Space');
  await viewer.waitForTimeout(650);
  const seven=await sample(viewer,7000);
  console.log('COP plus six',JSON.stringify(seven));
  assert.ok(seven.uploads>0);
  assert.ok(seven.previews.every(n=>n===0),'hidden rides do no work');
  assert.equal(seven.bytesPerSecond,0,'hidden rides are unsubscribed');
  assert.ok(await hosts.evaluate(()=>seats.every(s=>s.status().videoFrames>0)));
  await shot('seven');
  await viewer.keyboard.up('Space');
  await choose('floss-boss');
  await viewer.waitForFunction(()=>raxOskie().rails.every(s=>s.remote));
  await viewer.waitForFunction(()=>raxOskie().rails.every(s=>s.mode==='board'),null,{timeout:50000});
  await viewer.waitForTimeout(350);
  await shot('boards');
  const seen=await viewer.evaluate(()=>({stats:raxOskie(),videoFrames,gameFrames,railBytes,
    games:Array.from(document.querySelectorAll('iframe'),el=>el.title)}));
  const outcomes=await hosts.evaluate(()=>seats.map(s=>s.status()));
  console.log('Viewer',seen.games,seen.railBytes,'bytes. Scores',outcomes.map(s=>s.score));
  assert.equal(seen.videoFrames,0);
  assert.equal(seen.games.some(name=>rides.some(r=>r.title===name)),false);
  for (const [i,s] of outcomes.entries()) {
    assert.equal(s.mode,'board');
    assert.ok(s.hits>=rides[i].goal);
    assert.equal(s.score,s.result.score);
    assert.equal(s.result.handle,handles[i]);
    assert.equal(s.result.verification,'server-replayed');
    assert.deepEqual(seen.stats.rails[i].leaders,[['@'+handles[i],s.score]]);
  }
  await viewer.waitForFunction(()=>raxOskie().rails.every(s=>s.mode==='ready' && !s.remote));
  await viewer.waitForTimeout(500);
  await shot('champions');
  await hosts.close();

  // Leave the viewing position, dock with F and beat a ride with a held
  // mouse. Use only the projected screen, like a person in the room.
  await viewer.keyboard.press('Escape');
  await viewer.waitForFunction(()=>!raxDebug().dock);
  await faceStone(app,viewer,OSKIE_PANEL);
  await viewer.waitForFunction(()=>raxDebug().focus==='panel:rail-floss-boss');
  await viewer.keyboard.press('f');
  await viewer.waitForFunction(()=>raxDebug().dock?.t===1 && document.querySelector('iframe[title="Floss Boss"]'));
  // HUD regions can move after a player leaves. Follow the current screen
  // rectangle throughout the run, including when the density changes.
  const readPanel=async()=>({...await viewer.evaluate(()=>raxOskie().rails[0]),...await gameGlass(viewer)});
  const aim=(b,x,y)=>viewer.mouse.move(b.left+x*b.dx,b.top+y*b.dy);
  await aim(await readPanel(),128,226);
  await viewer.mouse.down();
  await viewer.waitForFunction(()=>raxOskie().rails[0].mode==='ride');
  // Offer a page replacement during the local run. Even if the rest of
  // the room is idle, the player gets to finish and see the signed score.
  const health=await (await fetch(base+'/health')).json();
  let windows=0;
  await viewer.route('**/health', route=>route.fulfill({json:{...health,pageBuild:'next-ride',pageLive:null}}));
  await viewer.route('**/release-window', route=>{
    windows++;
    return route.fulfill({json:{active:false,reset:0,reloadAt:1}});
  });
  const driver=fresh('floss-boss');
  let previous;
  const until=performance.now()+55000;
  while (performance.now()<until) {
    const state=await readPanel();
    if (state.mode!=='ride') break;
    if (previous && state.hits>previous.hits) driver.done|=1<<previous.i;
    const d=targets(driver,state.clock+3).find(d=>d.age>=25);
    if (d) {
      previous={i:d.i,hits:state.hits};
      await aim(state,d.x,d.y);
    }
    await viewer.waitForTimeout(45);
  }
  await viewer.mouse.up();
  await shot('win');
  await viewer.waitForFunction(()=>raxOskie().rails[0].mode==='board',null,{timeout:5000});
  await viewer.waitForTimeout(250);
  await shot('score');
  const finish=await viewer.evaluate(()=>raxOskie().rails[0]);
  console.log('Mouse',finish.hits,finish.score,finish.leaders);
  assert.ok(finish.hits>=rides[0].goal);
  assert.ok(finish.leaders.some(([who,n])=>who==='@gardener' && n===finish.score));
  assert.ok(windows>0,'the release arrived during play');
  await viewer.keyboard.press('Space');
  await viewer.waitForFunction(()=>raxOskie().rails[0].mode==='ride');
  const updated=viewer.waitForEvent('framenavigated',f=>f===viewer.mainFrame());
  await viewer.keyboard.press('Escape');
  await updated;
  await viewer.waitForFunction(()=>window.raxDebug?.().seat>=0 && !raxDebug().dock && !document.querySelector('iframe[title="Floss Boss"]'));
  assert.equal(await viewer.evaluate(()=>raxOskie().rails[0].mode),'ready');
  assert.equal(await viewer.evaluate(()=>performance.getEntriesByType('navigation')[0].type),'reload');
  assert.deepEqual(errors,[]);
} catch(e) {
  console.error('Players',await hosts?.evaluate(()=>window.seats?.map(s=>s.status())).catch(()=>{}));
  console.error('Watcher',await viewer?.evaluate(()=>window.raxOskie?.()).catch(()=>{}));
  throw e;
} finally {await browser?.close();await app.close();}
