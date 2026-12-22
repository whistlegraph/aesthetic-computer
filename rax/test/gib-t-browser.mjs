// Real Rax room, camera, swim and socket ticket. Intercept all checkout I/O.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { randomBytes } from 'node:crypto';
import { existsSync, mkdirSync, writeFileSync } from 'node:fs';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { PNG } from 'pngjs';
import { spawnSync } from 'node:child_process';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createGibTHandler } from '../../system/netlify/functions/gib-t.mjs';
import { createRaxServer } from '../server.mjs';
import { readGibT } from '../gib-t-ticket.mjs';
import { rack, shopName, shirtColors } from '../gib-t-product.mjs';
import { tables } from '../midlife.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { shopPose } from '../gib-place.mjs';
import { exhibits } from '../gib-showroom.mjs';
import { supportLink } from '../gib-t.mjs';
import { CFG, SINK_TICKS, SWIM_TICKS } from '../world.mjs';
import { rackApproach } from '../raxette.mjs';

const gibKey = randomBytes(32);
const split = !!process.env.GIB_T_SPLIT;
const steam = !!process.env.GIB_T_STEAM;
const ff1 = split || !!process.env.GIB_T_FF1;
const mobile = !!process.env.GIB_T_MOBILE;
const air = !!process.env.GIB_T_AIR;
const rocket = process.env.GIB_T_AIR==='rocket';
const impact = ['shot','landing'].includes(process.env.GIB_T_AIR)?process.env.GIB_T_AIR:'blast';
const software=!ff1 && !!process.env.GIB_T_SOFT;
const label=(steam?'steam':mobile?'mobile':split?'split':ff1?'tv':software?'software':'web')+
  (rocket?'-rocket':air?impact==='blast'?'-air':'-'+impact:'');
const capture = process.env.GIB_T_CAPTURE;
if (capture) mkdirSync(capture,{recursive:true});
const stateDir=await mkdtemp(join(tmpdir(),'rax-gib-'));
const name='MiXy';
const palette=[0x37ffb0,0xff3f99,0x090419,0xffcf02,0x69bcff];
const colors=palette.map(c=>({r:c>>16,g:c>>8&255,b:c&255}));
let postPhone;
const app = createRaxServer({ guests:true, listHandles:async()=>[], prefix:'/rax', gibKey, stateDir,
  verifyIdentity:async token=>({handle:name,sub:'test:'+token}),
  resolveHandleColors:async()=>colors,
  gibPhonePost:(...args)=>postPhone(...args) });
let browser;
try { await exercise(); }
finally { await browser?.close(); await app.close(); await rm(stateDir,{recursive:true,force:true}); }

async function exercise() {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const linux=process.platform==='linux';
  browser = await chromium.launch({
    channel:existsSync('/Applications/Google Chrome.app') || (!ff1 && existsSync('/usr/bin/google-chrome')) ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader','--disable-background-timer-throttling',
      ...(linux?['--ignore-gpu-blocklist',...(ff1 ?
        ['--use-angle=vulkan','--enable-features=Vulkan','--use-vulkan=native','--disable-vulkan-surface'] :
        ['--use-angle=gl'])]:[]),
      '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1'],
  });
  const page = await browser.newPage({viewport:ff1?{width:1280,height:720}:{width:960,height:600},hasTouch:ff1,...(mobile && phoneInput),isMobile:mobile});
  page.context().setDefaultTimeout(12000);
  const errors=[], posts=[];
  if(!process.env.GIB_T_GUEST) await page.addInitScript(()=>{ if(window===top) window.acTOKEN='gib-fixture'; });
  page.on('pageerror',e=>{ errors.push(e.message); console.error(e); });
  page.on('console',msg=>{
    if(/Gib T .*unavailable|WebGPU validation|GL_INVALID|un(captured|handled).*GPU/i.test(msg.text())) errors.push(msg.text().slice(0,160));
  });
  const root='https://aesthetic.computer/api/gib-t';
  const base='http://127.0.0.1:'+app.server.address().port;
  let decline=true, record, phoneURL, pauseUpload;
  const sessions=[], monthly=[];
  let supporting=false;
  const stripe={checkout:{sessions:{create:async params=>{
    sessions.push(params);
    return {id:'cs_fake',url:'https://checkout.stripe.com/c/pay/cs_test_fixture',expires_at:Math.floor(Date.now()/1000)+3600};
  }}}};
  const store={
    async insertOne(doc){assert.equal(record,undefined);record=doc;},
    async findOne(where){return record?._id===where._id?record:null;},
    async updateOne(where,change){
      assert.equal(where._id,record._id);
      for(const [path,value] of Object.entries(change.$set)){
        const [,size]=path.split('.');
        (record.checkout??={})[size]=value;
      }
      return {matchedCount:1};
    },
  };
  const handler=createGibTHandler({stripe,key:gibKey,collection:async()=>store});
  postPhone=async (destination,{body,headers,method})=>{
    const size=ff1?'2XL':'XL';
    assert.equal(destination,'http://127.0.0.1:8888/api/gib-t/'+size);
    const parts=[];
    for await(const part of body) parts.push(part);
    const rawBody=Buffer.concat(parts);
    posts.push({grant:readGibT(headers.authorization.slice(7),gibKey),body:rawBody,url:root+'/'+size});
    if(pauseUpload) await pauseUpload;
    if(decline) return Response.json({error:'Offline'},{status:503});
    const result=await handler({httpMethod:method,path:'/api/gib-t/'+size,headers:{...headers,'content-type':headers['Content-Type']},rawBody});
    if(result.statusCode===200) phoneURL=JSON.parse(result.body).url;
    return new Response(result.body,{status:result.statusCode});
  };
  // Real HTML, PNG processing and redirects. No request reaches a provider.
  async function intercept(context){
    await context.route('**/*',async route=>{
      const request=route.request(), url=new URL(request.url());
      if(url.origin===base) return route.continue();
      if(url.hostname==='cdn.auth0.com') return route.fulfill({
        contentType:'text/javascript', body:`window.auth0={createAuth0Client:async()=>({
          isAuthenticated:async()=>true,getTokenSilently:async()=>'fixture-token'
        })}`,
      });
      if(url.pathname==='/api/gives') return route.fulfill({json:{activeSubscribers:1}});
      if(url.pathname==='/api/give') {
        assert.equal(request.headers().authorization,'Bearer fixture-token');
        monthly.push(JSON.parse(request.postData()));
        return route.fulfill({status:supporting?409:200,json:supporting ?
          {code:'already_supporting'}:{url:'https://pay.aesthetic.computer/monthly'}});
      }
      if(url.pathname==='/support.html' || url.pathname==='/give.mjs') {
        const html=url.pathname==='/support.html';
        const file=new URL('../../system/public/give.aesthetic.computer/'+(html?'index.html':'give.mjs'),import.meta.url);
        return route.fulfill({contentType:html?'text/html':'text/javascript',body:await readFile(file)});
      }
      if(url.pathname==='/monthly' || url.pathname==='/handle')
        return route.fulfill({contentType:'text/html',body:'Support fixture'});
      if(!request.url().startsWith(root+'/')) return route.abort();
      const cors={'Access-Control-Allow-Origin':'*','Access-Control-Allow-Headers':'Authorization, Content-Type'};
      if(request.method()==='OPTIONS') return route.fulfill({status:204,headers:cors});
      const headers=request.headers(), rawBody=request.postDataBuffer();
      if(request.method()==='POST' && headers['content-type']==='image/png') {
        posts.push({grant:readGibT(headers.authorization?.slice(7),gibKey),body:rawBody,url:request.url()});
        if(decline) return route.fulfill({status:503,headers:cors,json:{error:'Offline'}});
      }
      const result=await handler({httpMethod:request.method(),path:url.pathname,headers,rawBody});
      assert.ok(!url.pathname.endsWith('/phone'),'TV uploads stay on the game origin');
      // Stop at the exact Location. Chromium can follow 303s outside the
      // original route handler. No external checkout page is needed here.
      if(result.statusCode===303) {
        assert.equal(result.headers.Location,'https://checkout.stripe.com/c/pay/cs_test_fixture');
        return route.fulfill({contentType:'text/html',body:'<p>Stripe fixture</p>'});
      }
      return route.fulfill({status:result.statusCode,headers:{...cors,...result.headers},body:result.body});
    });
  }
  await intercept(page.context());
  if(software) await page.addInitScript(()=>{
    const getContext=HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext=function(kind,...args){
      return kind.startsWith('webgl')?null:getContext.call(this,kind,...args);
    };
  });
  if(steam) await page.addInitScript(()=>{
    Object.defineProperties(window,{raxConsole:{value:true},raxSteam:{value:true}});
  });
  // Keep the real game socket, but give the shop a local, read-only news feed.
  let feeds = 0, closedFeeds = 0;
  await page.routeWebSocket(/^wss:\/\/chat-clock\.aesthetic\.computer\/?$/, socket => {
    feeds++;
    socket.onMessage(() => errors.push('the ticker sent a message'));
    socket.onClose(() => closedFeeds++);
    socket.send(JSON.stringify({type:'connected',content:{messages:[
      {id:'a',from:'mira',text:'Hello from the clock tower'},
      {id:'b',from:'otto',text:'See you on the roof!'},
    ]}}));
  });
  let tickets=0;
  page.on('websocket',socket=>socket.on('framesent',({payload})=>{
    if(payload.toString().includes('"gib-t"')) tickets++;
  }));
  await page.addInitScript(ff1=>{
    window.testPad={connected:true,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    window.pads=ff1?[testPad]:[];
    Object.defineProperty(navigator,'getGamepads',{value:()=>pads});
  },ff1||steam);
  const shot=async name=>{ if(capture) await page.screenshot({path:capture+'/'+label+'-'+name+'.png'}); };
  const press=async button=>{
    for(const pressed of [true,false]){
      await page.evaluate(([button,pressed])=>Object.assign(testPad.buttons[button],{pressed,value:+pressed}),[button,pressed]);
      // Give the 4K camera a frame to sample both the press and the release.
      await Promise.all([page.waitForTimeout(160),page.evaluate(()=>new Promise(done=>
        requestAnimationFrame(()=>requestAnimationFrame(()=>done()))))]);
    }
  };
  // The sea assertion below samples blue water. At sunset the same
  // surface reflects the orange sky, so use a repeatable daylight sky.
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/rax/?debug&sun=0.42&'+(ff1?'console=ff1':'gl'));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  let room = [...app.rooms.values()].find(r=>r.match.seats.some(s=>s?.player));
  room.match.now=()=>Date.UTC(2026,11,13);
  let seat=room.match.seats[await page.evaluate(()=>raxDebug().seat)];
  const member=[...room.sessions.values()].find(m=>m.seat===seat.player.seat);
  let other;
  if(split) {
    await page.evaluate(()=>pads.push({...structuredClone(testPad),index:1}));
    const pane=page.locator('iframe[data-rax-seat="1"]');
    await pane.waitFor();
    other=await (await pane.elementHandle()).contentFrame();
    await other.waitForFunction(()=>window.rax?.state().you.seated);
    await page.waitForFunction(()=>document.querySelector('#game').clientWidth===640);
    assert.equal(await other.locator('#game').evaluate(c=>c.clientWidth),640);
  }
  const swim=()=>{
    if (member.room.key !== GIB_ROOM) return member.room.match.seats[member.seat]?.player.midlife;
    const s=member.room.match.seats[member.seat];
    return {...shopPose(s.player,member.gibVisit?.kind),forward:s.last.fwd||0};
  };
  const wait=async test=>{
    for(let i=0;i<360 && !test();i++) await delay(50);
    assert.ok(test(),JSON.stringify({state:swim(),errors}));
  };
  const tag=page.locator('#gib-item'), samples=page.locator('.gib-wall');
  const film=page.locator('#gib-replay');
  const sample=sku=>page.locator('.gib-wall[data-sku="'+sku+'"]');
  const buy=tag.locator('.buy'), qr=tag.locator('.qr'), image=tag.locator('.image canvas');
  const tap=async node=>mobile?node.tap():node.click();
  const closed=()=>tag.waitFor({state:'hidden',timeout:4500});
  const open=()=>tag.waitFor({state:'visible',timeout:4500});
  const active=()=>page.evaluate(()=>document.activeElement.className);
  const grid=width=>page.waitForFunction(w=>document.querySelector('#game').raxStats.grid.width===w,width);
  // Wait for the bowl to be in view. A cold GPU can still be rendering
  // the initial sky drop after a fixed delay, especially on a split TV.
  await page.waitForFunction(()=>raxDebug().player?.y<2 && !raxDebug().orbitMix);
  await wait(()=>seat.player.onGround);
  // Start sound as it would be for a player already in control. Creating
  // the first AudioContext can otherwise consume the whole respawn window.
  await page.evaluate(()=>raxSfx.wake());
  assert.equal(await page.locator('#game').getAttribute('data-engine'),ff1?'webgpu':software?'canvas2d':'webgl2');
  assert.equal(feeds,0,'the bowl no longer opens the Laklok feed');
  assert.ok(await tag.isHidden());
  assert.equal(await page.locator('#gib-offer,#gib-shop,.gib-product,dialog[open]').count(),0);
  const life=seat.player.life;
  assert.ok(await film.isHidden());
  seat.bops=3;
  if(air){
    const p=seat.player;
    if(rocket){
      // Observe actual submissions to each lens, without adding a debug
      // API or changing the film clock. A moving stand-in fails this test.
      await page.evaluate(async()=>{
        const {Projector}=await import('./project.mjs');
        const {roxCase}=await import('./rox-model.mjs');
        const {ROCKET_PHASE}=await import('./rocket-fire.mjs');
        const {skinOf}=await import('./skin.mjs');
        const {keyOf}=await import('./texture-keys.mjs');
        const metal=keyOf('fn:metal:64');
        const {replayCamera,draw}=Projector.prototype;
        const views=new WeakMap();
        window.projected={wall:{},full:{}};
        Projector.prototype.replayCamera=function(...args) {
          const lens=replayCamera.apply(this,args);
          const seen=document.querySelector('#gib-replay').ariaExpanded==='true' ? projected.full : projected.wall;
          views.set(this,{lens,seen});
          return lens;
        };
        Projector.prototype.draw=function(mesh,...args) {
          const view=views.get(this);
          if(view) {
            if(skinOf(mesh)?.[0]===metal) view.metal=true;
            if(mesh===roxCase && view.metal && view.lens.lit) view.seen.armed=true;
            if(mesh?.[3]<-8-24*ROCKET_PHASE && view.lens.rocketWaves?.[3]>0) view.seen.blast=true;
          }
          return draw.call(this,mesh,...args);
        };
      });
      // Take the real launcher, give the camera a running start and fire
      // into the floor. The knockout takes the gun out of the next snapshot.
      const m=room.match, shooter=seat.player;
      Object.assign(shooter,rackApproach(shooter.seat,'rocket'),{y:CFG.eyeHeight,vx:0,vy:0,vz:0,skyEntry:false});
      assert.ok(m.pressStone('rocket',shooter.seat,m.bowlTurn));
      Object.assign(shooter,{x:1,z:5,yaw:0,pitch:0,health:1});
      await page.evaluate(()=>raxLook({yaw:0,pitch:0}));
      await delay(2800);
      await shot('armed');
      await page.evaluate(()=>raxLook({yaw:0,pitch:-49}));
      await wait(()=>seat.player.pitch<-45);
      await delay(120);
      m.useItem(seat,{use:true});
      assert.ok(m.rockets.at(-1)?.rox);
    } else if(impact==='landing'){
      p.landingHit={mph:58,up:-.93,heading:.7};
      room.match.landBody(seat,p,{...p,vx:5,vz:-3,vy:-25});
    } else if(impact==='shot'){
      room.match.bullets.push({x:p.x,y:p.y-.56,z:p.z-.4,vx:0,vy:0,vz:36,
        owner:p.seat,born:room.match.tick,safeUntil:room.match.tick,bounces:1,id:999});
    } else room.match.explode({x:p.x+.24,y:p.y-.9,z:p.z-.25,owner:-1},p.seat);
    await wait(()=>swim()?.phase==='fall' && swim().elapsed>.1);
    assert.ok(room.match.events.some(e=>e.type==='gib' && e.kind===impact && e.seat===p.seat && e.tick===swim().tick));
  } else {
    Object.assign(seat.player,{x:0,z:-21,y:8,vx:0,vy:0,vz:0,onGround:false,skyEntry:false,pitch:0});
    await wait(()=>seat.player.seaTicks>0);
  }
  if(ff1) await page.evaluate(()=>{testPad.axes[1]=-1;});
  else await page.keyboard.down('w');
  if(software && !air) {
    // Let the next snapshot skip the old .22–.35 capture window entirely.
    seat.player.seaTicks=Math.max(seat.player.seaTicks,SWIM_TICKS+Math.ceil(.4*SINK_TICKS));
  }
  // A WebGPU screenshot can block the first gamepad sample for several
  // hundred milliseconds. Observe the live movement before taking it.
  await wait(()=>swim()?.z>.5||seat.player.life!==life);
  if(air) {
    assert.equal(seat.player.life,life,'the first stroke must reach the entrance before respawn');
    await shot('entry');
  }
  else assert.ok(seat.player.alive && swim().elapsed<0,'steering during the dissolve');
  await wait(()=>member.room.key===GIB_ROOM);
  room=member.room;
  seat=room.match.seats[member.seat];
  assert.ok(seat.player.alive && !seat.player.midlife,'in the shared shop as a walking player');
  assert.equal(seat.bops,3,'keep the bank on arrival');
  if(ff1) await page.evaluate(()=>{testPad.axes[1]=0;});
  else await page.keyboard.up('w');
  await wait(()=>swim()?.forward===0);

  await sample('royal').waitFor({state:'visible'});
  await delay(300);
  assert.equal(feeds,1,'the Gib Room opens the ticker');
  assert.ok(await tag.isHidden(),'no shop menu on entry');
  assert.equal(await samples.count(),steam?rack.length:exhibits.length);
  assert.match(await page.locator('#game').getAttribute('aria-label'),/“o” in “rax bowl”/);
  await shot('midlife');
  const scan=tag.locator('.scan'), pay=tag.locator('.pay');
  const choice=name=>tag.getByRole('button',{name,exact:true});
  const look=async sku=>{
    const sample=exhibits.find(e=>e.item.sku===sku);
    const yaw=sample?Math.atan2(sample.x+swim().x,sample.z-swim().z)*180/Math.PI:0;
    await page.evaluate(yaw=>raxLook({yaw,pitch:0}),yaw);
    await wait(()=>Math.abs(Math.sin((swim().yaw-yaw)*Math.PI/360))<.002);
    await delay(120);
  };
  // The private replay opens in this seat's canvas without inspecting,
  // ordering or sending a shirt. Closing it returns to the same spot.
  await film.waitFor({state:'visible'});
  if(rocket) await page.waitForFunction(()=>projected.wall.armed && projected.wall.blast);
  const here=swim();
  const changes=(a,b)=>{
    assert.equal(a.data.length,b.data.length);
    let moving=0;
    for(let i=0;i<a.data.length;i+=4) if(Math.abs(a.data[i]-b.data[i])>15) moving++;
    return moving/(a.width*a.height);
  };
  const checkWall=!mobile && !ff1 && !software && !air;
  if(checkWall) {
    const {x,y,width,height}=await film.boundingBox();
    const clip={x:x+5,y:y+5,width:width-10,height:height-10};
    const wall=async()=>PNG.sync.read(await page.screenshot({clip}));
    const first=await wall();
    await delay(650);
    const playing=changes(first,await wall());
    await page.emulateMedia({reducedMotion:'reduce'});
    await delay(300);
    const poster=await wall();
    await delay(650);
    const paused=changes(poster,await wall());
    assert.ok(playing>paused+.01,`wall movement ${playing}, reduced motion ${paused}`);
    // Opening it explicitly may still play the full replay.
  }
  if(mobile) await page.setViewportSize({width:390,height:844});
  if(ff1 || impact==='shot') {
    await look();
    await page.locator('#gib-replay.aimed').waitFor();
    if(ff1) await press(7);
    else await page.keyboard.press('f');
  } else await tap(film);
  await page.waitForFunction(()=>document.querySelector('#gib-replay').ariaExpanded==='true');
  await delay(200);
  const screen=await film.boundingBox();
  assert.deepEqual(screen,await page.locator('#game').boundingBox());
  assert.ok(await tag.isHidden());
  assert.equal(await page.locator('.gib-wall:visible').count(),0);
  if(other) {
    assert.ok(await other.locator('#gib-replay').isHidden());
    const yaw=await other.evaluate(()=>raxDebug().yaw);
    await page.evaluate(()=>{pads[1].axes[2]=.75; testPad.axes[1]=-.75;});
    await other.waitForFunction(y=>Math.abs(raxDebug().yaw-y)>1,yaw);
    await page.evaluate(()=>{pads[1].axes[2]=0; testPad.axes[1]=0;});
  }
  await shot('replay');
  const one=PNG.sync.read(await page.screenshot({clip:screen}));
  await delay(2300);
  const two=PNG.sync.read(await page.screenshot({clip:screen}));
  assert.ok(changes(one,two)>.008,'the full replay is moving');
  await shot('impact');
  if(rocket) await page.waitForFunction(()=>projected.full.armed && projected.full.blast);
  if(ff1) await press(1);
  else if(mobile) await tap(film);
  else await page.keyboard.press('Escape');
  await sample('royal').waitFor({state:'visible'});
  assert.equal(await film.getAttribute('aria-expanded'),'false');
  assert.ok(await film.isVisible(),'the same film stays on the wall after viewing');
  assert.equal(member.room.key,GIB_ROOM);
  assert.equal(seat.player.life,life);
  assert.ok(Math.hypot(swim().x-here.x,swim().z-here.z)<.05);
  assert.equal(tickets,0);
  assert.equal(posts.length,0);
  if(checkWall) await page.emulateMedia({reducedMotion:'no-preference'});
  if(mobile) await page.setViewportSize({width:960,height:600});
  await page.evaluate(({yaw,pitch})=>raxLook({yaw,pitch}),here);
  await delay(160);
  const show=async (sku,how)=>{
    if(ff1 || how) {
      await look(sku);
      await page.locator('.gib-wall.aimed[data-sku="'+sku+'"]').waitFor({state:'visible',timeout:4500});
      if(ff1) await press(how??7);
      else await page.keyboard.press(how);
    } else await tap(sample(sku));
    await open();
    assert.equal(await tag.getAttribute('data-sku'),sku);
    assert.equal(await tag.getAttribute('role'),'group');
    assert.equal(await page.locator('.gib-wall[aria-expanded=true]').count(),1);
    assert.equal(await tag.evaluate(el=>el.matches(':modal')),false);
    if(!steam && !process.env.GIB_T_GUEST) assert.match(await tag.getAttribute('aria-label'),/@MiXy/);
    if(split) {
      assert.ok(await other.locator('#gib-item').isHidden());
      assert.ok(await other.locator('.gib-wall:visible').count()===0);
    }
  };
  const back=async ()=>ff1?press(1):mobile?tap(tag.locator('.close')):page.keyboard.press('Escape');
  const touch=mobile && await page.context().newCDPSession(page);
  const walk=async stop=>{
    if(touch) {
      const {x,y,r}=await page.evaluate(()=>raxDebug().touchPad.home);
      await touch.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[{id:1,x,y}]});
      await touch.send('Input.dispatchTouchEvent',{type:'touchMove',touchPoints:[{id:1,x,y:y-r-4}]});
    }
    else if(ff1) await page.evaluate(()=>{testPad.axes[1]=-1;});
    else await page.keyboard.down('w');
    await wait(stop);
    if(touch) await touch.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
    else if(ff1) await page.evaluate(()=>{testPad.axes[1]=0;});
    else await page.keyboard.up('w');
    await wait(()=>!swim()?.forward);
  };
  const finish=async ()=>{
    await walk(()=>swim()?.phase===(air?'exit':'pull'));
    assert.ok(swim().z>tables.at(-1).z);
    await shot('exit');
    assert.notEqual(member.room.key,GIB_ROOM);
    await wait(()=>member.room.match.seats[member.seat]?.player.life===life+1);
    const returned=member.room.match.seats[member.seat];
    assert.equal(!!returned.pop,!!seat.pop);
    assert.equal(returned.sunglasses,seat.sunglasses);
    assert.equal(returned.bops||0,seat.bops||0);
    if(returned.sunglasses) {
      await page.waitForFunction(lens=>raxDebug().alive && raxDebug().sunglasses===lens,returned.sunglasses);
      if(!mobile && !ff1) {
        const command=async(line,lens)=>{
          await page.keyboard.press('KeyT');
          await page.keyboard.type(line);
          await page.keyboard.press('Enter');
          await wait(()=>returned.sunglasses===lens);
          await page.waitForFunction(lens=>raxDebug().sunglasses===lens,lens);
          assert.ok(await page.evaluate(()=>!rax.state().said.some(m=>/^\/(shades|sunglasses)/.test(m.text))));
        };
        await command('/shades','yellow');
        await command('/sunglasses dark','dark');
        await shot('dark');
        await command('/shades off','off');
        await shot('clear');
        assert.equal(returned.bops,3);
      }
    }
    await closed();
    await wait(()=>closedFeeds===feeds);
    assert.ok(await film.isHidden());
    assert.equal(await page.locator('.gib-wall:visible').count(),0);
    assert.equal(await tag.locator('.image canvas,.qr canvas,a[href]').count(),0);
    assert.deepEqual(errors,[]);
  };
  const decode=(png,expected)=>{
    const read=spawnSync('zbarimg',['--quiet','--raw','-'],{input:png,encoding:'utf8'});
    if(read.error?.code==='ENOENT') return;
    assert.equal(read.status,0,'read the rendered QR');
    assert.ok(read.stdout.trim()===expected,'QR points to the right destination');
  };
  const code=async (file,url)=>{
    await qr.waitFor();
    if(!ff1) assert.equal(await pay.getAttribute('href'),url);
    else assert.ok(await pay.isHidden());
    const box=await tag.boundingBox(), screen=page.viewportSize();
    assert.ok(box.x>=0 && box.y>=0 && box.x+box.width<=screen.width/(split?2:1)+1 &&
      box.y+box.height<=screen.height+1,'the code fits this seat');
    assert.ok(await tag.evaluate(el=>Array.from(el.querySelectorAll('canvas,button,a'))
      .filter(n=>n.offsetParent===el)
      .every(n=>n.offsetLeft+n.offsetWidth<=el.clientWidth+1 && n.offsetTop+n.offsetHeight<=el.clientHeight+1)));
    await shot(file);
    decode(await qr.screenshot(),url);
  };
  const monthlyStand=async ()=>{
    const before=tickets,uploaded=posts.length,orders=sessions.length;
    await show('handle-colors',ff1?2:undefined);
    assert.match(await tag.getAttribute('aria-label'),/\$8\/mo/);
    assert.equal(await tag.locator('[aria-pressed]:visible').count(),0);
    assert.ok(await tag.locator('.proof').isHidden());
    assert.equal(await active(),ff1?'scan':'buy');
    await shot('handle-colors');
    if(ff1) await press(0); else await tap(scan);
    await code('support',supportLink());
    assert.equal(monthly.length,0,'generating a subscription code stays local');
    await back();
    if(!mobile && !ff1) {
      assert.equal(await buy.innerText(),'Subscribe');
      for(const duplicate of [false,true]) {
        supporting=duplicate;
        const tab=page.context().waitForEvent('page');
        await buy.click();
        const checkout=await tab;
        await checkout.waitForURL(duplicate?'https://aesthetic.computer/handle':'https://pay.aesthetic.computer/monthly');
        assert.deepEqual(monthly.at(-1),{amount:800,currency:'usd',recurring:true,source:'handle-colors'});
        await checkout.close();
        await page.bringToFront();
        await tap(tag.locator('.back'));
      }
    }
    await back();
    await closed();
    if(ff1) await look();
    assert.equal(tickets,before);
    assert.equal(posts.length,uploaded);
    assert.equal(sessions.length,orders);
  };
  if(process.env.GIB_T_WALK) {
    assert.ok(!steam);
    await page.keyboard.press('f');
    assert.ok(await tag.isHidden(),'no item in the center aisle');
    await show('royal');
    await shot('walk-shirt');
    if(!mobile && !ff1) {
      await show('pop');
      assert.ok(await choice('M').isHidden(),'switch directly between nearby samples');
      await back();
      await closed();
      await show('royal','e');
      await look();
    } else if(ff1) await look();
    assert.equal(tickets,0);
    await back();
    await closed();
    await monthlyStand();
    await show('pop');
    const pop=tag.locator('.pop');
    assert.ok(await pop.isDisabled());
    assert.ok(!seat.pop);
    seat.bops=11;
    await page.waitForFunction(()=>!document.querySelector('#gib-item .pop').disabled);
    await tap(pop);
    assert.match(await pop.getAttribute('aria-label'),/^Confirm Pop, 8 bops/);
    assert.equal(seat.bops,11);
    await shot('pop');
    await back();
    await show('pop');
    assert.match(await pop.getAttribute('aria-label'),/^Get Pop/);
    await tap(pop);
    if(mobile) await tap(pop); else await page.keyboard.press('Enter');
    await wait(()=>seat.pop);
    await closed();
    assert.ok(await sample('pop').isHidden(),'the buyer loses the Pop target');
    assert.ok(await page.locator('#gib-item .pop:visible').count()===0);
    assert.equal(seat.bops,3);
    await shot('owned');
    await show('sunglasses');
    const shades=tag.locator('.sunglasses');
    assert.ok(await shades.isDisabled());
    assert.equal(await tag.locator('[aria-pressed]:visible').count(),5);
    assert.equal(await tag.locator('.proof:visible,.buy:visible,.scan:visible').count(),0);
    seat.bops=19;
    await page.waitForFunction(()=>!document.querySelector('#gib-item .sunglasses').disabled);
    if(ff1) {
      assert.equal(await active(),'rose');
      await press(15); await press(15); await press(0);
      await press(13);
      assert.equal(await active(),'sunglasses');
      await press(0);
    } else {
      await tap(choice('blue'));
      await tap(shades);
    }
    assert.match(await shades.getAttribute('aria-label'),/^Confirm blue, 16 bops/);
    assert.equal(seat.bops,19);
    await shot('sunglasses');
    if(ff1) await press(0); else await tap(shades);
    await wait(()=>seat.sunglasses==='blue');
    await closed();
    assert.equal(seat.bops,3);
    assert.ok(await sample('sunglasses').isVisible());
    if(ff1) await look();
    assert.equal(tickets,0);
    assert.equal(posts.length,0);
    await finish();
    console.log(label,'item controls, monthly support, Pop, sunglasses and walk-away passed');
    return;
  }

  const display=rack[0];
  if(label==='tv') {
    await page.setViewportSize({width:1920,height:1080});
    await grid(640);
  }
  if(mobile) {
    await look(display.sku);
    await page.setViewportSize({width:390,height:844});
    await delay(400);
  }
  await show(display.sku);
  assert.ok(await page.locator('#steam-link').isHidden());
  assert.ok(await page.locator('#steam-switch').isHidden());
  if(steam) {
    assert.equal(await tag.locator('.qr,.pay,.buy,.scan,a,.pop,[aria-pressed]').count(),0);
    assert.doesNotMatch(await tag.innerText(),/Stripe|Printful|\$|checkout|phone/i);
  } else {
    assert.doesNotMatch(await tag.locator('.terms').textContent(),/Enter through/,'the film still has its print');
    assert.equal(await active(),'M');
    if(!ff1) assert.ok(await buy.isDisabled());
    assert.ok(await scan.isDisabled());
    if(!ff1 && !mobile) {
      for(const color of shirtColors) {
        const button=tag.locator('.'+color.sku);
        await button.click();
        assert.equal(await button.getAttribute('aria-pressed'),'true');
        assert.equal(await button.getAttribute('aria-label'),color.name);
        assert.ok((await tag.getAttribute('aria-label')).includes(color.name));
      }
      await tag.locator('.royal').click();
      await page.keyboard.press('ArrowDown');
      await page.keyboard.press('ArrowRight');
      await page.keyboard.press('ArrowRight');
      assert.equal(await active(),'M');
    }
  }
  await shot('item');
  if(!steam) {
    if(ff1) await press(10);
    else if(mobile) await tap(tag.locator('.proof'));
    else await page.keyboard.press('z');
  }
  const preview=await image.evaluate(c=>c.toDataURL().split(',')[1]);
  const bytes=Buffer.from(preview,'base64'),frozen=PNG.sync.read(bytes);
  const testPresence=label==='web' && !process.env.GIB_T_GUEST;
  if(testPresence) {
    // Presence can follow the picture. Each revision starts with the same
    // underlying exposure, including while inspecting a print.
    const initial=await image.elementHandle();
    room.setHandleColors(name,null);
    await page.waitForFunction(c=>!c.isConnected,initial);
    const plain=await image.elementHandle();
    assert.ok(await image.evaluate(c=>c.toDataURL().split(',')[1])!==preview);
    await shot('default-ink');
    room.setHandleColors(name,colors);
    await page.waitForFunction(c=>!c.isConnected,plain);
    assert.ok(await image.evaluate(c=>c.toDataURL().split(',')[1])===preview,'restore from the original');
  }
  if(capture) writeFileSync(capture+'/'+label+'-print.png',bytes);
  await shot('proof');
  assert.equal(frozen.width,1800);
  assert.equal(frozen.height,1800);
  decode(bytes,'https://rax.ac/');
  if(!process.env.GIB_T_GUEST) {
    const hits=new Map();
    for(let y=Math.floor(.7*frozen.height);y<frozen.height;y++) for(let x=0;x<frozen.width*.6;x++) {
      const i=(y*frozen.width+x)*4;
      const rgb=frozen.data.readUIntBE(i,3);
      if(palette.includes(rgb)) hits.set(rgb,1+(hits.get(rgb)||0));
    }
    for(const color of palette) assert.ok(hits.get(color)>100,'print includes ink #'+color.toString(16));
  }
  assert.equal(frozen.data[3],0,'transparent corner');
  const alpha=(x,y)=>frozen.data[(y*1800+x)*4+3];
  for(let y=0;y<255;y+=15) for(let x=600;x<900;x+=15) {
    assert.ok([0,255].includes(alpha(x,y)));
    for(let v=0;v<15;v++) for(let u=0;u<15;u++) assert.equal(alpha(x+u,y+v),alpha(x,y));
  }
  assert.equal(frozen.data[(900*1800+900)*4+3],255,'solid center');
  // This seat wears red. Sample inside the cotton fade and away from the
  // badge. The old burst backdrop had no flagstones and the sinking eye
  // saw only the blue ocean, even though both produced valid PNGs.
  let red=0,stone=0,sea=0;
  for(let y=360;y<1440;y+=12) for(let x=360;x<1440;x+=12) {
    const i=4*(y*frozen.width+x), r=frozen.data[i], g=frozen.data[i+1], b=frozen.data[i+2];
    if(r>110 && r>1.7*g && r>1.7*b) red++;
    if(Math.max(r,g,b)-Math.min(r,g,b)<49 && Math.min(r,g,b)>57 && Math.max(r,g,b)<195) stone++;
    if(b>1.27*r && b>58 && b>g) sea++;
  }
  assert.ok(red>125,'the local gib is visible');
  assert.ok(air ? stone>600 : sea>200,'the bowl or the sea is visible');
  assert.equal(tickets,0);
  assert.equal(posts.length,0,'viewing and customizing a sample stays local');
  await back();
  if(steam) {
    await closed();
    assert.equal(sessions.length,0);
    await finish();
    console.log(label,'local image only');
    return;
  }
  const size=ff1?'2XL':'XL';
  const sku=ff1?'red':mobile?'black':'royal';
  if(ff1) {
    await press(12);
    assert.equal(await active(),'red');
    await press(0);
    assert.equal(await tag.locator('.red').getAttribute('aria-pressed'),'true');
    for(const button of [13,13,14,14]) await press(button);
    assert.equal(await active(),size);
    await press(0);
  } else if(mobile) {
    await tap(tag.locator('.black'));
    await tap(choice(size));
  } else {
    await page.keyboard.press('ArrowRight');
    await page.keyboard.press('ArrowRight');
    assert.equal(await active(),size);
    assert.equal(await choice(size).getAttribute('aria-pressed'),'false');
    await page.keyboard.press('Enter');
  }
  assert.equal(await choice(size).getAttribute('aria-pressed'),'true');
  assert.equal(await active(),ff1?'scan':'buy');
  await shot('selected');
  if(!mobile) {
    if(ff1) await press(0); else await page.keyboard.press('Enter');
    await tag.locator('.message',{hasText:'Shop offline'}).waitFor({state:'attached'});
    assert.equal(page.context().pages().length,1,'no blank checkout popup');
    assert.equal(posts[0].url,root+'/'+size);
    assert.equal(await active(),ff1?'scan':'buy');
  }
  decline=false;
  if(mobile) {
    let scans=0;
    await page.exposeFunction('scanShown',()=>{scans++;});
    await page.evaluate(()=>{
      new MutationObserver(()=>{if(document.querySelector('.qr canvas')) window.scanShown();})
        .observe(document.querySelector('#gib-item'),{childList:true,subtree:true});
    });
    await buy.tap();
    await page.getByText('Stripe fixture').waitFor();
    assert.equal(scans,0);
    assert.equal(page.context().pages().length,1);
    assert.equal(page.url(),root+'/pay/'+posts[0].grant+'/'+size);
  } else {
    if(ff1) await press(0);
    else await scan.click();
    await qr.waitFor();
    assert.equal(page.context().pages().length,1,'Get QR never opens another window');
    if(label==='tv') {
      await page.setViewportSize({width:3840,height:2160});
      await grid(640);
      await page.waitForFunction(()=>document.querySelector('#gib-item').clientWidth>960);
    }
    await code('checkout',phoneURL);
    if(ff1) {
      const phone=await browser.newPage({viewport:{width:390,height:844},isMobile:true,...phoneInput});
      await intercept(phone.context());
      await phone.goto(phoneURL);
      await phone.getByText('Stripe fixture').waitFor();
      await page.bringToFront();
      const depth=swim().y;
      await back();
      await back();
      await closed();
      assert.equal(swim().y,depth,'B returns to the room without diving');
      const ticketCount=tickets;
      await press(2);
      await open();
      await press(0);
      await qr.waitFor();
      assert.equal(tickets,ticketCount,'reuse the same handoff on the same visit');
      await back();
      await back();
      await look();
    } else {
      await tap(tag.locator('.back'));
      const tab=page.context().waitForEvent('page');
      await buy.click();
      const checkout=await tab;
      await checkout.getByText('Stripe fixture').waitFor();
      await checkout.close();
      await page.bringToFront();
      assert.ok(await pay.isVisible(),'a link remains if a popup is blocked');
      await page.setViewportSize({width:520,height:320});
      await delay(400);
      await code('compact',phoneURL);
      await page.setViewportSize({width:960,height:600});
    }
  }
  assert.equal(posts.length,mobile?1:2);
  assert.ok(posts[0].grant);
  for(const post of posts) {
    assert.equal(post.grant,posts[0].grant);
    assert.ok(PNG.sync.read(post.body).data.equals(frozen.data),'upload matches the approved pixels');
  }
  assert.equal(sessions.length,1);
  assert.equal(sessions[0].metadata.size,size);
  assert.equal(sessions[0].metadata.color,sku);
  assert.equal(sessions[0].line_items[0].price_data.unit_amount,display.cents);
  assert.equal(phoneURL,root+'/pay/'+posts[0].grant+'/'+size);
  if(testPresence) {
    // A new palette retires the cached QR. Switching samples during the
    // next upload must never show that response on the other item.
    room.setHandleColors(name,null);
    await qr.waitFor({state:'hidden'});
    assert.equal(await pay.getAttribute('href'),null);
    decline=true;
    let release;
    pauseUpload=new Promise(resolve=>{release=resolve;});
    try {
      await scan.click();
      await wait(()=>posts.length===3);
      assert.notEqual(posts.at(-1).grant,posts[0].grant);
      await show('pop');
    } finally { release(); }
    await delay(300);
    assert.equal(await tag.getAttribute('data-sku'),'pop');
    assert.ok(await qr.isHidden());
    assert.equal(await tag.locator('.message').textContent(),'');
    assert.equal(sessions.length,1);
  }
  if(!mobile) await finish();
  assert.deepEqual(errors,[]);
  console.log(label,shopName(display),'preview, purchase and handoff passed');
}
