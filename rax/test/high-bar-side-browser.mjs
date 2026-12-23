// A second eye stands off the end of the rail and watches a swing from
// the side: what every other player sees of the body on the bar.
// ART_CAPTURE=dir keeps the frames. RAX_GL=1 draws them with WebGL2.
// RAX_GIANTS=1 pumps on into giants. RAX_EYE=1 keeps the gymnast's own eye,
// RAX_EYE=3 the gymnast's device camera behind the body.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {join} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,FOCUSED_BOWL} from '../world.mjs';
import {tide} from '../bowl-ship.mjs';
import {HIGH_BAR,swingPower} from '../high-bar.mjs';

const gl=!!process.env.RAX_GL, giants=!!process.env.RAX_GIANTS, own=process.env.RAX_EYE;
const out=process.env.ART_CAPTURE, frames=+process.env.RAX_FRAMES || 44;
const clock=Date.now, shift=Math.round(1000*(32-tide(clock()/1000).age));
Date.now=()=>clock()+shift;
const app=createRaxServer({guests:true,keeper:'host',defaultBowlMode:FOCUSED_BOWL,
  listHandles:async()=>[],verifyIdentity:async handle=>({handle,sub:'test:'+handle}),resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  const args=!gl ? ['--disable-webgl'] : channel && process.platform==='linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']
    : ['--enable-unsafe-swiftshader','--use-angle=swiftshader'];
  browser=await chromium.launch({channel,args});
  const errors=[];
  const open=async (path,token)=>{
    const page=await browser.newPage({viewport:{width:840,height:630}});
    page.on('pageerror',e=>errors.push(e.message));
    await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
    await page.addInitScript(token=>{
      if (token) window.acTOKEN=token;
      window.RTCPeerConnection=undefined;
    },token);
    await page.goto(base+path+'debug&grain=0&lens=0'+(gl?'&gl=1&pixel=2&fovea=0':''));
    return page;
  };
  const page=await open('/~highbar?','rose');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  await page.waitForFunction(()=>raxDebug().barReach && !raxDebug().walkingToPoint);
  await delay(350);
  const match=app.rooms.get(STAGE).match;
  const seat=match.seats[await page.evaluate(()=>raxDebug().seat)];
  // The watcher is a second player on the walk, off the end of the rail
  // and a step out, so the near post hides a strip behind the gymnast.
  const side=await open('/~highbar?','lily');
  await side.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  await side.waitForFunction(()=>raxDebug().barReach && !raxDebug().walkingToPoint);
  const stand={x:HIGH_BAR.x+4.9,z:HIGH_BAR.z+1.1};
  await side.evaluate(stand=>rax.walkTo(stand,{within:.25,seconds:20}),stand);
  const at=await side.evaluate(()=>rax.state().you);
  const yaw=Math.atan2(HIGH_BAR.x-at.x,HIGH_BAR.z-.2-at.z)*180/Math.PI;
  await side.evaluate(yaw=>setInterval(()=>raxLook({yaw,pitch:7}),16),yaw);
  // Reel the device camera in to the eye, then on into the long lens.
  for (const eye of own==='1' ? [side,page] : [side]) {
    await eye.bringToFront();
    await eye.mouse.move(420,315);
    for (let i=0;i<40 && await eye.evaluate(()=>raxDebug().third);i++) { await eye.mouse.wheel(0,-120); await delay(60); }
  }
  await delay(600);
  console.log('watcher',at.x.toFixed(2),at.z.toFixed(2),yaw.toFixed(0));
  await page.keyboard.press('Space');
  await page.waitForFunction(()=>raxDebug().highBar);
  const shown=own ? page : side;
  if (own) console.log('own eye',await page.evaluate(bar=>{const {origin,player,third}=raxDebug(); return {third,fromRail:+Math.hypot(origin.x-player.x,origin.y-bar.y,origin.z-bar.z).toFixed(2)};},HIGH_BAR));
  let n=0;
  const shot=async()=>{
    const g=seat.player.highBar;
    if (out && g) await shown.screenshot({type:'jpeg',quality:60,...(!own && {clip:{x:130,y:30,width:580,height:480}}),
      path:join(out,'swing-'+String(n++).padStart(3,'0')+'.jpg')});
  };
  for (let i=0;i<4;i++) { await delay(120); await shot(); } // (the dead hang)
  let dir=1, held='w', reversals=0, peak=0;
  await page.keyboard.down(held);
  const start=clock();
  while (n<frames && clock()-start<60000) {
    const g=seat.player.highBar;
    assert.ok(g,'grip lost during swing');
    peak=Math.max(peak,Math.abs(g.angle));
    const power=swingPower(g);
    if (g.speed*dir<-.12 && power<1) {
      reversals++;
      dir=-dir;
      if (held) await page.keyboard.up(held);
      held=!giants && power>.55 ? null : dir>0 ? 'w' : 's'; // (coast at about level with the rail)
      if (held) await page.keyboard.down(held);
    }
    if (giants ? g.giants>=1 : reversals>=5) await shot();
    else await delay(12);
  }
  if (held) await page.keyboard.up(held);
  assert.ok(peak>.8,'the swing never grew');
  assert.deepEqual(errors,[]);
  console.log((gl?'webgl2':'webgpu')+(giants?' giants':' swing'),n,'frames, peak',peak.toFixed(2),'rad');
} finally {
  await browser?.close();
  await app.close();
  Date.now=clock;
}
