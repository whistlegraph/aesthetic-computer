// RAX_COMPETITIVE=1 checks two signed players on the competitive court.
// Delay only ball packets by default. RAX_TEST_RTT=200 adds 100 ms on
// both directions of the socket, including movement input and pings.
// Add RAX_TEST_SPIKE=1 to shoot before the new ping has been measured.
// RAX_RTC=1 with RAX_TEST_DROP_KICK=1 loses the first datagram. Set it
// to all to force the ordered echo to win despite later motion packets.
// RAX_TEST_OBSERVER=1 adds a second page without a local kick preview.
// RAX_TEST_PREVIEW=1 checks the Backquote overlay before and after contact.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, COMPETITIVE, CFG, HZ } from '../world.mjs';
import { SERVE } from '../bowl-soccer.mjs';
import { BALL, FLIGHT_TICKS } from '../ball.mjs';
import { tide } from '../bowl-ship.mjs';

const competitive = process.env.RAX_COMPETITIVE === '1';
const room = competitive ? COMPETITIVE : STAGE;
const movementRTC = process.env.RAX_RTC === '1';
const dropKick = process.env.RAX_TEST_DROP_KICK;
const roundTrip = Number(process.env.RAX_TEST_RTT) || 0;
const spike = process.env.RAX_TEST_SPIKE === '1';
const preview = process.env.RAX_TEST_PREVIEW === '1';
if (competitive) {
  const clock = Date.now, shift = Math.round((78-tide(clock()/1000).age)*1000);
  Date.now = () => clock()+shift;
}
const app = createRaxServer({guests:!competitive, resolveHandleColors:async()=>null, movementRTC, listHandles:async()=>['tester','watcher'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
const errors = [];
let browser;

async function join(handle) {
  const page = await browser.newPage({viewport:{width:384,height:240}});
  page.on('pageerror',error=>errors.push(error.message));
  await page.addInitScript(name=>{ window.acTOKEN=name; },handle);
  if (competitive) await page.route('**/*',r=>r.request().url().startsWith('http://127.0.0.1:') ? r.continue() : r.abort());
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
          const path = props.physicsDebug?.ball;
          if (path && window.trace) {
            if (path.forecast.some(p=>p.kick)) window.aimed = true;
            if (path.pending && path.here[2] > path.server[2]) window.predicted = true;
            if (!path.pending && ball.panels.lastTouch != null && path.trail.length>1)
              window.confirmed = true;
          }
          if (ball?.contacts?.kick && window.trace) {
            trace.push({z:ball.z,at:performance.timeOrigin+performance.now(),
              hit:ball.contacts.kick.tick,owner:ball.panels.lastTouch});
          }
          return render(props);
        };
        return view;
      }`});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/'+(competitive ? '~'+room : '')+
    (process.env.RAX_TEST_CPU ? '?debug&grain=0&lens=0' : '?debug&gl=1'));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  if (movementRTC) await page.waitForFunction(()=>raxMovement().open);
  await page.mouse.click(192,120);
  return page;
}

try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:[...(process.env.RAX_TEST_CPU ? ['--disable-webgl'] : process.platform==='linux'?['--enable-gpu','--use-angle=gl']:[]),'--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const page = await join('tester');
  const observer = (competitive || process.env.RAX_TEST_OBSERVER==='1') && await join('watcher');
  const tabs = observer ? [page,observer] : [page];
  const seat = await page.evaluate(()=>raxDebug().seat);
  const {match,clients,bowlBall:game} = app.rooms.get(STAGE);
  if (!competitive) match.now = () => Date.UTC(2026,11,13);
  if (observer) {
    const other = await observer.evaluate(()=>raxDebug().seat);
    assert.notEqual(other,seat);
    Object.assign(match.seats[other].player,{x:7,z:3,y:CFG.eyeHeight,vx:0,vy:0,vz:0,skyEntry:false,onGround:true});
  }
  // Each simulation step replaces the pose. Fetch it after the last await.
  const player = match.seats[seat].player;
  Object.assign(player,{x:0,z:0,y:CFG.eyeHeight,vx:0,vy:0,vz:0,skyEntry:false,onGround:true});
  if (competitive) {
    Object.assign(player,{x:-10.2,z:SERVE.z});
    assert.ok(player.alive);
    assert.ok(match.pressStone('soccer',seat,match.bowlTurn), match.stageScheme+' / '+match.bowlScheme);
    Object.assign(player,{x:0,z:0});
  } else assert.ok(game.open({x:-10.2,y:CFG.eyeHeight,z:SERVE.z,alive:true}));
  for (let i=0;i<4*HZ;i++) game.step();
  const start = preview ? 3.65 : 1.65;
  Object.assign(game.ball,{x:0,y:BALL.r,z:start,vx:0,vy:0,vz:0});
  await page.waitForFunction(z=>window.shown?.z===z && Math.abs(raxDebug().player.z)<.1,start);
  if (observer) await observer.waitForFunction(z=>window.shown?.z===z,start);
  assert.equal(await page.evaluate(()=>raxDebug().ballPreview),null);
  if (preview) {
    await page.keyboard.press('Backquote');
    await page.waitForFunction(()=>raxDebug().ballPreview?.forecast.length);
  }
  const delay = roundTrip ? roundTrip/2 : 200;
  let echo, fast=0, repeats=0, flights=0, longest=0;
  for (const socket of clients.keys()) {
    if (socket.movementPeer) {
      let kickTick;
      const peer=socket.movementPeer, sendDatagram=peer.send.bind(peer);
      peer.send = (text,reserve) => {
        if (typeof text !== 'string') return sendDatagram(text,reserve); // packed poses
        const packet = JSON.parse(text);
        if (packet.ball?.panels?.cue === 'kick') {
          fast++;
          kickTick = packet.ball.tick;
          assert.ok(Buffer.byteLength(text) <= 1200);
          if (dropKick==='1' || dropKick==='all') return;
        }
        if (packet.flight) {
          assert.equal(reserve,2048);
          longest = Math.max(longest,Buffer.byteLength(text));
          assert.ok(longest <= 512);
          assert.equal(packet.flight.panels.phase,'play');
          if (packet.flight.panels.cue === 'kick') {
            assert.equal(packet.flight.tick,kickTick);
            repeats++;
            if (dropKick === 'all') return;
          } else if (kickTick != null) {
            assert.ok(packet.after >= kickTick && packet.after < packet.flight.tick);
            flights++;
          }
        }
        return sendDatagram(text,reserve);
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
  for (const tab of tabs) await tab.evaluate(()=>{
    window.trace = [];
    window.sounds = [];
    const play = raxSfx.soccer.bind(raxSfx);
    raxSfx.soccer = (cue,b) => {
      if (cue==='kick') sounds.push(performance.timeOrigin+performance.now());
      play(cue,b);
    };
  });
  await page.evaluate(()=>{
    rax.look({yaw:0,pitch:0});
    void rax.move({fwd:1,seconds:3});
  });
  // The game caps the simulation debt per render. On a slow adapter a
  // fixed wall-clock keypress can end before the foot reaches the ball.
  await page.waitForFunction(z=>raxDebug().player.z>z+.85,start,{timeout:5000});
  await page.evaluate(()=>rax.stop());
  await Promise.all(tabs.map(tab=>tab.waitForFunction(seat=>shown.panels.lastTouch===seat,seat,{timeout:5000})));
  await page.waitForTimeout(300);
  const check = async tab => {
    const {hits,sounds} = await tab.evaluate(()=>({hits:trace,sounds:window.sounds}));
    assert.ok(hits.length && echo);
    assert.equal(sounds.length,1,'one kick sound despite the delayed confirmation');
    assert.equal(new Set(hits.map(p=>p.hit)).size,1,'one flash origin');
    for (let i=1;i<hits.length;i++) assert.ok(hits[i].z>=hits[i-1].z-.04,'no rewind on confirmation');
    if (!movementRTC || dropKick==='all') assert.ok(hits.every(p=>p.at>=echo || p.owner==null),
      'a later flight cannot take possession ahead of a missing strike');
    // A lost kick waits up to a flight interval, then a render frame.
    // At short delays either lane can legitimately win that race.
    else if (dropKick!=='1' || delay > (FLIGHT_TICKS+2)*1000/HZ)
      assert.ok(hits.some(p=>p.at<echo && p.owner===seat),'the fast lane confirmed the strike');
    return {hits,sounds};
  };
  const {hits,sounds} = await check(page);
  if (observer) {
    const remote = await check(observer);
    assert.ok(remote.hits.every(p=>p.owner===seat),'the observer only saw confirmed possession');
    const lead = Math.round(echo-remote.hits[0].at);
    console.log('Observer saw the kick',Math.abs(lead),'ms',lead>=0?'before':'after','ordered delivery.');
  }
  if (movementRTC) {
    assert.equal(fast,tabs.length,'one fast copy per page');
    assert.equal(repeats,tabs.length,'one repeat per page in a flight slot');
    assert.ok(flights>0,'further movement sent over the fast lane');
  }
  assert.ok(hits.some(p=>p.z>start+.05 && p.at<echo),'the ball moved before the ordered echo');
  assert.ok(sounds[0]<echo,'the strike sounded before confirmation');
  if (preview) {
    assert.ok(await page.evaluate(()=>window.aimed && window.predicted && window.confirmed),
      'saw the approaching foot, local shot and confirmed flight');
    await page.keyboard.press('Backquote');
    await page.waitForFunction(()=>raxDebug().ballPreview===null);
  }
  await page.waitForFunction(()=>window.raxWire()?.ballFrames>0);
  if (competitive) {
    const receipts = await Promise.all(tabs.map(tab=>tab.evaluate(()=>rax.state().court)));
    assert.deepEqual(receipts[0],receipts[1]);
    assert.equal(receipts[0].game,'soccer');
    assert.equal(receipts[0].status,'live');
    // The court does not take public per-page telemetry.
    const {pages} = await (await fetch(new URL('/wire',page.url()))).json();
    assert.equal(pages.length,0);
  } else {
    // Wait for the real five-second report. A preview and its echo may land
    // in different windows, so check the room's per-page totals.
    const until = performance.now()+12000;
    let stats;
    while (!stats?.ballConfirms && performance.now()<until) {
      await page.waitForTimeout(250);
      const {pages} = await (await fetch(new URL('/wire',page.url()))).json();
      stats = pages.find(p=>p.ballConfirms);
    }
    assert.ok(stats?.ballConfirms,'the page reported its confirmed kick');
    // The shot can rebound into the same player before the report closes.
    assert.ok(stats.ballPreviews>=stats.ballConfirms+stats.ballRejects);
    assert.ok(stats.ballPackets>0 && stats.ballFrames>0);
    assert.ok(stats.ballAgeMs<=450);
    if (!movementRTC || dropKick==='all') assert.ok(stats.ballEchoMs>=delay/2);
    if (movementRTC) assert.ok(stats.ballFast>0 && stats.ballOld>0);
    else assert.equal(stats.ballFast,0);
    console.log('Wire report',stats.ballFrames,'frames,',stats.ballFast,'fast updates,',
      stats.ballEchoMs,'ms echo,',stats.ballHolds,'holds,',stats.ballSkips,'skips,',longest,'B max flight.');
  }
  assert.deepEqual(errors,[]);
  console.log(roundTrip ? (spike ? 'Sudden socket RTT' : 'Socket RTT') : 'Ordered ball delay',roundTrip || delay,'ms. First contact shown',Math.round(echo-hits[0].at),
    'ms before echo. Sound lead',Math.round(echo-sounds[0]),'ms.');
} finally {
  await browser?.close();
  await app.close();
}
