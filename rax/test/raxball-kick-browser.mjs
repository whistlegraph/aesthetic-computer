// Delay only ball packets by default. RAX_TEST_RTT=200 adds 100 ms on
// both directions of the socket, including movement input and pings.
// Add RAX_TEST_SPIKE=1 to shoot before the new ping has been measured.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, HZ } from '../world.mjs';
import { SERVE } from '../bowl-soccer.mjs';
import { BALL } from '../ball.mjs';

const movementRTC = process.env.RAX_RTC === '1';
const dropKick = process.env.RAX_TEST_DROP_KICK === '1';
const roundTrip = Number(process.env.RAX_TEST_RTT) || 0;
const spike = process.env.RAX_TEST_SPIKE === '1';
const app = createRaxServer({guests:true, movementRTC, listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:384,height:240}});
  const errors = [];
  page.on('pageerror',error=>errors.push(error.message));
  await page.addInitScript(()=>{ window.acTOKEN='tester'; });
  await page.route('**/view.mjs*', async route => {
    const source = new URL(route.request().url());
    if (source.searchParams.has('original')) return route.continue();
    source.searchParams.set('original','1');
    const url = JSON.stringify(source.href);
    await route.fulfill({contentType:'text/javascript',body:`
      export * from ${url};
      import {createView as original} from ${url};
      export async function createView(...args) {
        const view = await original(...args), render = view.render.bind(view);
        view.render = props => {
          const ball = props.balls?.[0];
          window.shown = ball;
          if (ball?.contacts?.kick && window.trace) {
            trace.push({z:ball.z,at:performance.timeOrigin+performance.now(),
              hit:ball.contacts.kick.tick,owner:ball.panels.lastTouch});
          }
          return render(props);
        };
        return view;
      }`});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  if (movementRTC) await page.waitForFunction(()=>raxMovement().open);
  await page.mouse.click(192,120);
  const seat = await page.evaluate(()=>raxDebug().seat);
  const {match,clients,bowlBall:game} = app.rooms.get(STAGE);
  match.now = () => Date.UTC(2026,11,13);
  const player = match.seats[seat].player;
  Object.assign(player,{x:0,z:0,y:CFG.eyeHeight,vx:0,vy:0,vz:0,skyEntry:false,onGround:true});
  assert.ok(game.open({x:-10.2,y:CFG.eyeHeight,z:SERVE.z,alive:true}));
  for (let i=0;i<4*HZ;i++) game.step();
  Object.assign(game.ball,{x:0,y:BALL.r,z:1.65,vx:0,vy:0,vz:0});
  await page.waitForFunction(()=>window.shown?.z===1.65 && Math.abs(raxDebug().player.z)<.1);
  const delay = roundTrip ? roundTrip/2 : 200;
  let echo, fast=0;
  for (const socket of clients.keys()) {
    if (socket.movementPeer) {
      const peer=socket.movementPeer, sendDatagram=peer.send.bind(peer);
      peer.send = text => {
        if (JSON.parse(text).ball?.panels?.cue === 'kick') {
          fast++;
          assert.ok(Buffer.byteLength(text) <= 1200);
          if (dropKick) return;
        }
        return sendDatagram(text);
      };
    }
    if (roundTrip) {
      const emit = socket.emit.bind(socket);
      socket.emit = (type,...args) => {
        if (type !== 'message') return emit(type,...args);
        setTimeout(()=>{ if (socket.readyState===1) emit(type,...args); },delay);
        return true;
      };
    }
    const send = socket.send.bind(socket);
    socket.send = (text,...args) => {
      const ball = typeof text === 'string' && text.startsWith('{"type":"ball",');
      if (!ball && !roundTrip) return send(text,...args);
      const kick = ball && JSON.parse(text).panels.cue === 'kick';
      setTimeout(() => {
        if (socket.readyState!==1) return;
        if (kick) echo ??= performance.timeOrigin+performance.now();
        send(text,...args);
      },delay);
    };
  }
  if (roundTrip && !spike) await page.waitForTimeout(2300); // allow a full ping cycle at this delay
  await page.evaluate(async()=>{
    window.trace = [];
    window.sounds = [];
    const play = raxSfx.soccer.bind(raxSfx);
    raxSfx.soccer = (cue,b) => {
      if (cue==='kick') sounds.push(performance.timeOrigin+performance.now());
      play(cue,b);
    };
    rax.look({yaw:0,pitch:0});
    await rax.move({fwd:1,seconds:.45});
  });
  await page.waitForFunction(seat=>shown.panels.lastTouch===seat,seat,{timeout:5000});
  await page.waitForTimeout(300);
  const {hits,sounds} = await page.evaluate(()=>({hits:trace,sounds:window.sounds}));
  assert.ok(hits.length && echo);
  if (movementRTC) assert.equal(fast,1,'one fast copy of the strike');
  assert.equal(sounds.length,1,'one kick sound despite the delayed confirmation');
  assert.equal(new Set(hits.map(p=>p.hit)).size,1,'one flash origin');
  assert.ok(hits.some(p=>p.z>1.7 && p.at<echo),'the ball moved before the ordered echo');
  if (!movementRTC || dropKick) assert.ok(hits.some(p=>p.owner==null && p.z>1.7 && p.at<echo),
    'a local prediction leaves the score with the room');
  assert.ok(sounds[0]<echo,'the strike sounded before confirmation');
  for (let i=1;i<hits.length;i++) assert.ok(hits[i].z>=hits[i-1].z-.04,'no rewind on confirmation');
  assert.deepEqual(errors,[]);
  console.log(roundTrip ? (spike ? 'Sudden socket RTT' : 'Socket RTT') : 'Ordered ball delay',roundTrip || delay,'ms. First contact shown',Math.round(echo-hits[0].at),
    'ms before echo. Sound lead',Math.round(echo-sounds[0]),'ms.');
} finally {
  await browser?.close();
  await app.close();
}
