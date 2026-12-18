// Real Rax room, camera, swim and socket ticket. Intercept all checkout I/O.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { randomBytes } from 'node:crypto';
import { existsSync, mkdirSync, writeFileSync } from 'node:fs';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { execFile, spawnSync } from 'node:child_process';
import { promisify } from 'node:util';
import { createGibTHandler } from '../../system/netlify/functions/gib-t.mjs';
import { createRaxServer } from '../server.mjs';
import { readGibT } from '../gib-t-ticket.mjs';
import { product, rack, gearWidth, shopName, shirtColors } from '../gib-t-product.mjs';
import { gate, tables } from '../midlife.mjs';
import { exhibits } from '../gib-showroom.mjs';
import { SINK_TICKS, SWIM_TICKS } from '../world.mjs';

const gibKey = randomBytes(32);
const split = !!process.env.GIB_T_SPLIT;
const steam = !!process.env.GIB_T_STEAM;
const ff1 = split || !!process.env.GIB_T_FF1;
const mobile = !!process.env.GIB_T_MOBILE;
const gear = process.env.GIB_T_GEAR && product(process.env.GIB_T_GEAR);
if (process.env.GIB_T_GEAR) assert.ok(gear?.variant && rack.includes(gear) && !steam,'choose a Gib Room accessory');
const air = !!process.env.GIB_T_AIR;
const impact = ['shot','landing'].includes(process.env.GIB_T_AIR)?process.env.GIB_T_AIR:'blast';
const software=!ff1 && !!process.env.GIB_T_SOFT;
const label=(steam?'steam':mobile?'mobile':split?'split':ff1?'tv':software?'software':'web')+
  (air?impact==='blast'?'-air':'-'+impact:'');
const capture = process.env.GIB_T_CAPTURE;
if (capture) mkdirSync(capture,{recursive:true});
let postPhone;
const app = createRaxServer({ guests:true, listHandles:async()=>[], prefix:'/rax', gibKey,
  gibPhonePost:(...args)=>postPhone(...args) });
let browser;
try { await exercise(); }
finally { await browser?.close(); await app.close(); }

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
  const page = await browser.newPage({viewport:ff1?{width:1280,height:720}:{width:960,height:600},hasTouch:mobile||ff1,isMobile:mobile});
  page.context().setDefaultTimeout(12000);
  const errors=[], posts=[];
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',msg=>{
    if(/Gib T .*unavailable|WebGPU validation|GL_INVALID|un(captured|handled).*GPU/i.test(msg.text())) errors.push(msg.text().slice(0,160));
  });
  const root='https://aesthetic.computer/api/gib-t';
  const base='http://127.0.0.1:'+app.server.address().port;
  let decline=true, record, phoneURL;
  const sessions=[];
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
    const size=gear?'OS':ff1?'2XL':'XL';
    assert.equal(destination,'http://127.0.0.1:8888/api/gib-t/'+size);
    const parts=[];
    for await(const part of body) parts.push(part);
    const rawBody=Buffer.concat(parts);
    posts.push({grant:readGibT(headers.authorization.slice(7),gibKey),body:rawBody,url:root+'/'+size});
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
  const room = [...app.rooms.values()].find(r=>r.match.seats.some(s=>s?.player));
  room.match.now=()=>Date.UTC(2026,11,13);
  const seat=room.match.seats[await page.evaluate(()=>raxDebug().seat)];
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
  const swim=()=>seat.player.midlife;
  const wait=async test=>{
    for(let i=0;i<360 && !test();i++) await delay(50);
    assert.ok(test(),JSON.stringify({state:swim(),errors}));
  };
  const offer=page.locator('#gib-offer'), dialog=page.locator('#gib-shop');
  const buy=dialog.locator('.buy');
  const tiles=dialog.locator('.gib-product'), samples=page.locator('.gib-wall');
  const sample=sku=>page.locator('.gib-wall[data-sku="'+sku+'"]');
  const colors=dialog.locator('.colors button');
  assert.deepEqual(rack.map(shopName),['Gib T','Matte print','Laptop sleeve']);
  const open=()=>dialog.locator('.proof').waitFor({state:'visible',timeout:4500});
  const catalog=async()=>{
    await tiles.first().waitFor({state:'visible',timeout:4500});
    assert.ok(await tiles.evaluateAll(nodes=>nodes.every(el=>el.style.width && el.style.height)),
      'products are placed before they become visible');
    assert.equal(await dialog.locator('.gib-product:visible').count(),rack.length);
    assert.ok(await buy.isHidden());
    const boxes=await tiles.evaluateAll(nodes=>nodes.map(node=>{
      const b=node.getBoundingClientRect(), art=node.firstElementChild.getBoundingClientRect();
      const dot=parseFloat(getComputedStyle(node).getPropertyValue('--gib-dot'));
      return {name:node.getAttribute('aria-label'),...b.toJSON(),fits:art.left>=b.left-.1 && art.right<=b.right+.1 &&
        art.top>=b.top-.1 && art.bottom<=b.bottom-22*dot+.1};
    }));
    const pane=await dialog.boundingBox();
    for(const [i,b] of boxes.entries()) {
      assert.ok(b.name.includes(shopName(rack[i])) && b.name.endsWith('$'+rack[i].cents/100));
      assert.ok(b.fits,b.name+' leaves room for its caption');
      assert.ok(b.left>=pane.x && b.top>=pane.y && b.right<=pane.x+pane.width && b.bottom<=pane.y+pane.height);
      assert.ok(!boxes.slice(i+1).some(c=>b.left<c.right && b.right>c.left && b.top<c.bottom && b.bottom>c.top));
    }
    assert.ok(await dialog.evaluate(el=>el.scrollHeight<=el.clientHeight+1 && el.scrollWidth<=el.clientWidth+1));
  };
  const backToRoom=async()=>{
    await press(1);
    await catalog();
    await press(1);
    await closed();
  };
  async function padChoose(item) {
    const [from,cols]=await tiles.evaluateAll(nodes=>[nodes.indexOf(document.activeElement),
      nodes.filter(n=>n.offsetTop===nodes[0].offsetTop).length]);
    const to=rack.indexOf(item);
    assert.ok(from>=0 && to>=0 && cols>=1);
    const rows=Math.floor(to/cols)-Math.floor(from/cols), across=to%cols-from%cols;
    for(let i=0;i<Math.abs(rows);i++) await press(rows<0?12:13);
    for(let i=0;i<Math.abs(across);i++) await press(across<0?14:15);
    assert.ok(await tiles.nth(to).evaluate(el=>document.activeElement===el),item.name);
    await press(0);
  }
  const grid=width=>page.waitForFunction(w=>document.querySelector('#game').raxStats.grid.width===w,width);
  const fits=async()=>{
    const pane=await page.locator('#game').boundingBox();
    assert.deepEqual(await dialog.boundingBox(),pane,'the shop belongs to this camera');
    assert.equal(await dialog.locator('.sizes button:visible').count(),steam?0:9);
    assert.equal(await dialog.locator('.colors button:visible').count(),steam?0:4);
    for (const box of await dialog.locator('button:visible, a:visible').evaluateAll(list=>list.map(b=>b.getBoundingClientRect().toJSON()))) {
      assert.ok(box.left>=pane.x && box.right<=pane.x+pane.width && box.top>=pane.y && box.bottom<=pane.y+pane.height);
    }
  };
  const closed=()=>dialog.waitFor({state:'hidden',timeout:4500});
  // Wait for the bowl to be in view. A cold GPU can still be rendering
  // the initial sky drop after a fixed delay, especially on a split TV.
  await page.waitForFunction(()=>raxDebug().player?.y<2 && !raxDebug().orbitMix);
  await wait(()=>seat.player.onGround);
  // Start sound as it would be for a player already in control. Creating
  // the first AudioContext can otherwise consume the whole respawn window.
  await page.evaluate(()=>raxSfx.wake());
  assert.equal(await page.locator('#game').getAttribute('data-engine'),ff1?'webgpu':software?'canvas2d':'webgl2');
  assert.equal(feeds,0,'the bowl no longer opens the Laklok feed');
  assert.ok(await offer.isHidden());
  const life=seat.player.life;
  if(air){
    const p=seat.player;
    if(impact==='landing'){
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
  if(software && gear && !air) {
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
  await wait(()=>swim()?.phase==='hall');
  if(ff1) await page.evaluate(()=>{testPad.axes[1]=0;});
  else await page.keyboard.up('w');
  await wait(()=>swim()?.forward===0);
  await offer.waitFor({state:'visible',timeout:3500});
  assert.match(await page.locator('#game').getAttribute('aria-label'),steam?/View your print/:/Walk past the tables/);
  await delay(300);
  assert.equal(feeds,1,'the Gib Room opens the ticker');
  await shot('midlife');
  assert.match(await page.locator('#game').getAttribute('aria-label'),/“o” in “rax bowl”/);
  assert.equal(await samples.count(),steam?0:rack.length+1);
  assert.equal(await page.locator('.gib-arrow').count(),0);
  if(process.env.GIB_T_WALK) {
    assert.ok(!ff1 && !steam && !gear);
    const touch=mobile && await page.context().newCDPSession(page);
    const walk=async stop=>{
      if(touch) await touch.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[{x:480,y:300}]});
      else await page.keyboard.down('w');
      await wait(stop);
      if(touch) await touch.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
      else await page.keyboard.up('w');
      await wait(()=>swim()?.forward===0);
    };
    const seen=new Set();
    for(const row of tables.filter(t=>t.side<0)) {
      await walk(()=>swim()?.phase==='hall' && swim().z>row.z-4.1);
      await delay(200);
      await shot('row-'+row.row);
      for(const {item} of exhibits.filter(e=>e.table.row===row.row)) {
        const button=sample(item.sku);
        await button.waitFor({state:'visible'});
        if(mobile) await button.tap(); else await button.click();
        if(item.sku==='pop') {
          await catalog();
          assert.ok(await dialog.locator('.gib-pop').evaluate(el=>el===document.activeElement));
          assert.ok(!seat.pop);
        } else {
          await open();
          assert.ok((await dialog.getAttribute('aria-label')).includes(item.name),item.sku);
        }
        seen.add(item.sku);
        await page.keyboard.press('Escape');
        await closed();
        assert.equal(swim().phase,'hall');
      }
    }
    assert.deepEqual(seen,new Set([...rack.map(item=>item.sku),'pop']));
    assert.equal(tickets,0);
    assert.equal(posts.length,0);
    await walk(()=>swim()?.phase===(air?'exit':'pull'));
    await wait(()=>seat.player.life===life+1);
    await offer.waitFor({state:'hidden'});
    await wait(()=>closedFeeds===feeds);
    assert.deepEqual(errors,[]);
    console.log(label,seen.size,'table previews and forward exit passed without a purchase');
    return;
  }
  if(!steam) {
    await sample('royal').waitFor({state:'visible'});
    assert.ok(await sample('sleeve').isHidden(),'distant tables leave the aisle free');
    if(ff1) {
      const shirt=exhibits.find(e=>e.item.sku==='royal');
      const yaw=Math.atan2(shirt.x+swim().x,shirt.z-swim().z)*180/Math.PI;
      await page.evaluate(yaw=>raxLook({yaw,pitch:0}),yaw);
      await wait(()=>Math.abs(swim().yaw-yaw)<.2);
      await press(7);
      await open();
      assert.match(await dialog.getAttribute('aria-label'),/True Royal/);
      await press(1);
      await closed();
      await page.evaluate(()=>raxLook({yaw:0,pitch:0}));
      await wait(()=>Math.abs(swim().yaw)<.2);
      assert.equal(tickets,0);
    } else {
      // Approach the next row for the sleeve, then double back for a shirt.
      for(const [key,stop,sku] of [
        ['w',z=>z>tables[0].z+.28,'sleeve'],['s',z=>z<gate.z+.77,'royal'],
      ]) {
        await page.keyboard.down(key);
        await wait(()=>swim()?.phase==='hall' && stop(swim().z));
        await page.keyboard.up(key);
        await wait(()=>swim()?.forward===0);
        if(mobile) await sample(sku).tap(); else await sample(sku).click();
        await open();
        assert.ok((await dialog.getAttribute('aria-label')).includes(product(sku).name));
        await page.keyboard.press('Escape');
        await closed();
      }
      assert.equal(tickets,0);
    }
  }
  if(gear) {
    if(mobile) await page.setViewportSize({width:390,height:844});
    if(ff1) await press(2);
    else if(mobile) await offer.tap();
    else await offer.click();
    await catalog();
    await shot('catalog');
    if (!ff1 && !mobile) {
      for (const [key,sku] of [['PageUp','sleeve'],['PageDown','royal'],['PageDown','art'],['PageDown','sleeve']]) {
        await page.keyboard.press(key);
        assert.ok(await tiles.nth(rack.indexOf(product(sku))).evaluate(el=>document.activeElement===el),sku);
      }
    }
    if(mobile) {
      for(const [width,height] of [[844,390],[390,844]]) {
        await page.setViewportSize({width,height});
        await page.waitForFunction(w=>document.querySelector('#gib-shop').clientWidth===w,width);
        await catalog();
      }
    }
    for (const item of rack.filter(x=>x.catalog)) {
      const tile=tiles.nth(rack.indexOf(item));
      if(ff1) await padChoose(item);
      else if(mobile) await tile.tap();
      else await tile.click();
      await open();
      assert.ok(await dialog.locator('.sizes').isHidden());
      assert.ok(await dialog.locator('.colors').isHidden());
      assert.equal(await buy.innerText(),ff1?'Get QR':'Checkout');
      assert.ok(await buy.evaluate(b=>b===document.activeElement));
      await shot(item.sku);
      const art=Buffer.from(await dialog.locator('.frame').evaluate(c=>c.toDataURL().split(',')[1]),'base64');
      const bitmap=PNG.sync.read(art);
      assert.equal(bitmap.width,gearWidth(item));
      assert.equal(bitmap.height,Math.round(bitmap.width/item.aspect));
      if(item.cut) {
        const {width,height,data}=bitmap;
        const alpha=(x,y)=>data[(Math.floor(y*height)*width+Math.floor(x*width))*4+3];
        assert.equal(alpha(0,0),0,'clear outside the cut line');
        if(item.sku==='sheet') {
          for(const y of [.18,.5,.82]) {
            assert.equal(alpha(.5,y),0,'clear between columns');
            for(const x of [.25,.75]) assert.equal(alpha(x,y),255,'solid sticker');
          }
          for(const y of [.34,.66]) for(const x of [.25,.75]) assert.equal(alpha(x,y),0,'clear between rows');
        } else assert.equal(alpha(.5,.5),255,'solid center');
      }
      if(capture) {
        const file=capture+'/'+label+'-'+item.sku+'-print.png';
        writeFileSync(file,art);
        // Keep the local room ticking during the full catalog scan.
        try {
          const {stdout}=await promisify(execFile)('zbarimg',['--quiet','--raw',file],{timeout:8000});
          assert.deepEqual(stdout.trim().split('\n'),Array(item.sku==='sheet'?6:1).fill('https://rax.ac/'),item.name);
        } catch(error) {
          if(error.code!=='ENOENT') throw error;
        }
      }
      if(item!==gear) {
        if(ff1) await press(1);
        else if(mobile) await dialog.locator('.close').tap();
        else await page.keyboard.press('Escape');
        await catalog();
        assert.ok(await tile.evaluate(el=>document.activeElement===el),'back restores the product');
        continue;
      }
      assert.equal(tickets,0);
      assert.equal(posts.length,0);
      decline=false;
      if(ff1) {
        await press(0);
        const qr=dialog.locator('.qr');
        await qr.waitFor({state:'visible'});
        assert.doesNotMatch(await qr.getAttribute('aria-label'),/Gib T|\bOS\b/);
        await shot('gear-code');
        const scan=spawnSync('zbarimg',['--quiet','--raw','-'],{input:await qr.screenshot(),encoding:'utf8'});
        if(scan.error?.code!=='ENOENT') assert.equal(scan.stdout.trim(),phoneURL);
        const phone=await browser.newPage({viewport:{width:390,height:844},isMobile:true});
        await intercept(phone.context());
        await phone.goto(phoneURL);
        await phone.getByText('Stripe fixture').waitFor();
      } else {
        const opened=mobile?Promise.resolve(page):page.context().waitForEvent('page');
        if (mobile) await buy.tap(); else await buy.click();
        await (await opened).getByText('Stripe fixture').waitFor();
      }
      assert.equal(posts.length,1);
      assert.deepEqual(PNG.sync.read(posts[0].body).data,bitmap.data);
      assert.equal(sessions.length,1);
      assert.equal(sessions[0].metadata.color,item.sku);
      assert.equal(sessions[0].metadata.size,'OS');
      assert.equal(sessions[0].line_items[0].price_data.unit_amount,item.cents);
      assert.equal(phoneURL,root+'/pay/'+posts[0].grant+'/OS');
      assert.deepEqual(errors,[]);
      console.log('Gib Room passed:', label, item.name, 'one-size checkout');
      return;
    }
    assert.fail('Missing item');
  }
  if(ff1&&!steam) {
    await press(2);
    await catalog();
    await shot('catalog');
    await padChoose(product('art'));
    await open();
    assert.equal(await buy.innerText(),'Get QR');
    assert.ok(await dialog.locator('.sizes').isHidden());
    await press(2);
    await page.waitForFunction(()=>{
      const image=document.querySelector('#gib-shop .frame').getBoundingClientRect();
      const box=document.querySelector('#gib-shop .proof').getBoundingClientRect();
      return box.height>0 && image.top>=box.top && image.bottom<=box.bottom;
    });
    await shot('pad');
    await press(1);
    await press(1);
    await catalog();
    await padChoose(product('royal'));
    await open();
    await backToRoom();
    assert.equal(tickets,0);
    assert.equal(posts.length,0);
  }
  assert.ok(await page.locator('#steam-link').isHidden());
  assert.ok(await page.locator('#steam-switch').isHidden());
  if(label==='tv') {
    await page.setViewportSize({width:1920,height:1080});
    // 720p and 1080p both use the same 640-unit grid. Wait for the
    // renderer to present its new pixel pitch before measuring the HUD.
    await page.waitForFunction(()=>document.querySelector('#gib-offer').clientHeight===144);
    await grid(640);
    assert.equal((await offer.boundingBox()).height,144);
    await shot('hd-offer');
  }
  if(label==='web') {
    await offer.focus();
    await page.keyboard.press('Enter');
  } else await page.keyboard.press('f');
  if(!steam) {
    await catalog();
    await shot('catalog');
    if (!ff1 && !mobile) {
      const pop=dialog.locator('.gib-pop');
      await pop.dispatchEvent('click');
      assert.equal(await pop.getAttribute('aria-disabled'),'true');
      assert.ok(!seat.pop);
      seat.bops=11;
      await page.waitForFunction(()=>document.querySelector('.gib-pop').getAttribute('aria-disabled')==='false');
      await pop.click();
      assert.match(await pop.getAttribute('aria-label'),/^Confirm Pop, 8 bops/);
      assert.equal(seat.bops,11);
      await shot('pop');
      await page.keyboard.press('Enter');
      await wait(()=>seat.pop);
      await page.waitForFunction(()=>document.querySelector('.gib-pop').getAttribute('aria-label')==='Pop, owned');
      await pop.dispatchEvent('click');
      assert.equal(seat.bops,3);
      assert.equal(tickets,0);
      assert.equal(posts.length,0);
      await shot('owned');
      await tiles.first().focus();
    }
    const stacked=await tiles.evaluateAll(nodes=>nodes[1].offsetTop!==nodes[0].offsetTop);
    await page.keyboard.press(stacked?'ArrowDown':'ArrowRight');
    assert.ok(await tiles.nth(1).evaluate(el=>document.activeElement===el));
    await page.keyboard.press(stacked?'ArrowUp':'ArrowLeft');
    await page.keyboard.press('Enter');
  }
  await open();
  if(steam) {
    assert.equal(await offer.getAttribute('aria-label'),'View gib pic');
    assert.equal(await dialog.locator('.qr,.pay,.buy,.sizes,.colors,a,#gib-terms,.gib-pop').count(),0);
    assert.doesNotMatch(await dialog.innerText(),/Stripe|Printful|\$|checkout|phone/i);
  } else {
    assert.equal(await buy.innerText(),'Pick size');
    assert.ok(await buy.isDisabled());
  }
  await shot('preview');
  await fits();
  if (label==='web') {
    for(const i of [1,2,3,0]) {
      const button=colors.nth(i), color=shirtColors[i];
      await button.click();
      assert.equal(await button.getAttribute('aria-pressed'),'true');
      assert.equal(await button.getAttribute('aria-label'),color.name);
      assert.ok((await dialog.getAttribute('aria-label')).includes(color.name));
      assert.equal(await dialog.locator('.proof svg path').first().getAttribute('fill'),color.hex);
      assert.equal(tickets,0);
      await shot(color.sku);
    }
    const before=await buy.boundingBox();
    await page.keyboard.press('[');
    await grid(320);
    await fits();
    assert.notDeepEqual(await buy.boundingBox(),before);
    await shot('coarse');
    await page.setViewportSize({width:320,height:510});
    await grid(107);
    await fits();
    await page.locator('#gib-ink').waitFor();
    await shot('narrow');
    await page.setViewportSize({width:960,height:600});
    await grid(320);
    await page.keyboard.press(']');
    await grid(480);
  }
  assert.ok(await dialog.evaluate(el=>el.scrollHeight<=el.clientHeight && el.scrollTop===0),'the HUD must fit without scrolling');
  if(!steam) await dialog.locator('.proof').click();
  const preview=await dialog.locator('.frame').evaluate(c=>c.toDataURL().split(',')[1]);
  const frozen=PNG.sync.read(Buffer.from(preview,'base64'));
  if(capture) writeFileSync(capture+'/'+label+'-print.png',Buffer.from(preview,'base64'));
  assert.equal(frozen.width,1800);
  assert.equal(frozen.height,1800);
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
  await page.keyboard.press('Escape');
  if(!steam) {
    await open();
    await page.keyboard.press('w');
    await page.keyboard.press('Escape');
    await catalog();
    await page.keyboard.press('Escape');
  }
  await closed();
  assert.equal(posts.length,0);
  assert.ok(await page.evaluate(()=>raxDebug().sheetOpen));
  await offer.waitFor({state:'visible'});
  const active=()=>page.evaluate(()=>document.activeElement.className||document.activeElement.textContent);
  const verifyUpload=()=>{
    assert.equal(posts.length,2);
    assert.ok(posts[0].grant);
    assert.equal(posts[0].grant,posts[1].grant);
    assert.deepEqual(PNG.sync.read(posts[0].body).data,frozen.data,'exact preview uploaded after consent');
  };
  if(steam){
    await press(2);
    await open();
    await press(1);
    await closed();
    assert.equal(tickets,0);
    assert.equal(posts.length,0);
    assert.equal(sessions.length,0);
    assert.equal(page.context().pages().length,1);
  } else if(ff1){
    await press(2);
    await catalog();
    await press(0);
    await open();
    assert.equal(await active(),'M');
    await press(12);
    assert.ok(await colors.nth(2).evaluate(el=>el===document.activeElement));
    await press(0);
    assert.equal(await colors.nth(2).getAttribute('aria-pressed'),'true');
    await press(13);
    assert.equal(await active(),'M');
    await press(13);
    assert.equal(await active(),'2XL');
    await press(0);
    assert.equal(await buy.innerText(),'Get QR');
    assert.equal(await active(),'buy');
    await press(13);
    assert.equal(await active(),'close');
    await page.evaluate(()=>{testPad.axes[1]=-1;});
    await delay(520);
    assert.equal(await active(),'buy','held stick steps once');
    await page.evaluate(()=>{testPad.axes[1]=0;});
    await delay(200);
    await press(split?2:10);
    assert.equal(await dialog.locator('.proof').getAttribute('aria-pressed'),'true');
    await shot('zoom');
    await press(1);
    await open();
    assert.equal(posts.length,0);
    await shot('shirt');
    await press(0);
    await dialog.locator('.message',{hasText:'Shop offline'}).waitFor({state:'attached'});
    assert.equal(posts[0].url,root+'/2XL');
    decline=false;
    await press(0);
    const qr=dialog.locator('.qr');
    await qr.waitFor({timeout:4500});
    verifyUpload();
    assert.equal(record.color,'red');
    assert.equal(sessions.length,1);
    assert.equal(phoneURL,root+'/pay/'+posts[0].grant+'/2XL');
    if(label==='tv') {
      await page.setViewportSize({width:3840,height:2160});
      await grid(640);
      await page.waitForFunction(()=>document.querySelector('#gib-shop').clientWidth===3840);
    }
    if(split) {
      assert.equal(await dialog.evaluate(el=>el.matches(':modal')),false);
      assert.equal(await other.locator('#gib-shop').isVisible(),false);
      assert.equal(await other.locator('#gib-offer').isVisible(),false);
      const bounds=await dialog.boundingBox();
      assert.ok(bounds.x>=0 && bounds.x+bounds.width<=641,'shop stays inside its own pane');
    }
    await shot('handoff');
    const code=await qr.screenshot();
    const scan=spawnSync('zbarimg',['--quiet','--raw','-'],{input:code,encoding:'utf8'});
    if(scan.error?.code!=='ENOENT') {
      assert.equal(scan.status,0,'read the QR on the television');
      assert.ok(scan.stdout.trim()===phoneURL,'the screen must point to the selected Stripe checkout');
      console.log('Decoded the rendered QR and verified the phone link.');
    }
    const phone=await browser.newPage({viewport:{width:390,height:844},hasTouch:true,isMobile:true});
    await intercept(phone.context());
    await phone.goto(scan.status===0?scan.stdout.trim():phoneURL);
    await phone.getByText('Stripe fixture').waitFor({timeout:7000});
    assert.equal(sessions.length,1);
    assert.equal(sessions[0].metadata.size,'2XL');
    assert.equal(sessions[0].metadata.color,'red');
    // Leave the phone on the checkout page while the TV resumes play.
    await page.bringToFront();
    const depth=swim().y;
    await backToRoom();
    assert.equal(swim().y,depth,'B closes the shop without diving');
    assert.ok(await qr.isHidden());
    const ticketCount=tickets;
    await press(2);
    await catalog();
    await press(0);
    await open();
    await press(0);
    await qr.waitFor({timeout:4500});
    assert.equal(tickets,ticketCount,'the same QR is reused for this item');
    assert.equal(posts.length,2,'no repeated PNG upload');
    await backToRoom();
  } else if(mobile) {
    await page.setViewportSize({width:390,height:844});
    await page.waitForFunction(()=>document.querySelector('#game').clientWidth===390);
    await sample('royal').tap();
    await open();
    await colors.last().tap();
    assert.equal(await colors.last().getAttribute('aria-pressed'),'true');
    await dialog.getByRole('button',{name:'XL',exact:true}).tap();
    await shot('selected');
    let scans=0;
    await page.exposeFunction('scanShown',()=>{scans++;});
    await page.evaluate(()=>{
      new MutationObserver(()=>{if(document.querySelector('.qr canvas')) window.scanShown();})
        .observe(document.querySelector('#gib-shop'),{childList:true,subtree:true});
    });
    decline=false;
    await buy.tap();
    await page.getByText('Stripe fixture').waitFor();
    assert.equal(scans,0);
    assert.equal(posts.length,1);
    assert.equal(sessions[0].metadata.size,'XL');
    assert.equal(sessions[0].metadata.color,'black');
    assert.equal(page.context().pages().length,1);
    assert.equal(page.url(),root+'/pay/'+posts[0].grant+'/XL');
    console.log('Mobile opened Stripe directly');
  } else {
    await sample('royal').click();
    await open();
    assert.equal(await active(),'M');
    await page.keyboard.press('ArrowDown');
    assert.equal(await active(),'2XL');
    await page.keyboard.press('ArrowLeft');
    assert.equal(await active(),'XL');
    assert.equal(await dialog.locator('.sizes [aria-pressed=true]').count(),0);
    await page.keyboard.press('Enter');
    assert.equal(await active(),'buy');
    assert.equal(posts.length,0);
    await shot('selected');
    await page.keyboard.press('Enter');
    await dialog.locator('.message',{hasText:'Shop offline'}).waitFor({state:'attached'});
    assert.equal(page.context().pages().length,1,'no blank checkout popup');
    assert.equal(posts[0].url,root+'/XL');
    decline=false;
    await page.setViewportSize({width:390,height:844});
    await delay(400);
    await dialog.getByRole('button',{name:'XL',exact:true}).click();
    await shot('mobile');
    const tab=page.context().waitForEvent('page');
    await buy.click();
    const checkout=await tab;
    await checkout.getByText('Stripe fixture').waitFor({timeout:7000});
    assert.equal(sessions.length,1);
    assert.equal(sessions[0].metadata.size,'XL');
    assert.ok(await dialog.locator('.qr canvas').isVisible());
    assert.ok(await dialog.locator('.pay').isVisible(),'Keep a real link if the browser blocks the popup');
    verifyUpload();
    await checkout.close();
    await page.bringToFront();
    await page.setViewportSize({width:520,height:320});
    await delay(400);
    await shot('compact');
    assert.ok(await dialog.evaluate(el=>el.scrollWidth<=el.clientWidth+1));
    await dialog.locator('.close').click();
    await closed();
  }
  if (mobile) {
    assert.equal(sessions.length,1);
  } else {
    await page.keyboard.down('w');
    await wait(()=>swim()?.phase===(air?'exit':'pull'));
    assert.ok(swim().z>tables.at(-1).z);
    await shot('exit');
    await wait(()=>seat.player.life===life+1);
    await page.keyboard.up('w');
    await offer.waitFor({state:'hidden'});
    assert.equal(await dialog.locator('.frame').count(),0);
    await wait(()=>closedFeeds===feeds);
  }
  assert.deepEqual(errors,[]);
  console.log('Gib T passed:',label,steam?'local print without checkout':ff1?'pad, in-game sizes and Stripe redirect':'keyboard, touch and Stripe redirect');
}
