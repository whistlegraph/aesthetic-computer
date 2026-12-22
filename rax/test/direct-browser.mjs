// Exercise the production page and both socket paths over loopback.
// Run with node rax/test/direct-browser.mjs. RAX_TEST_EDGE_FIRST=1
// simulates a blocked first attempt and switches back to direct play.
// RAX_TEST_PING_ONLY=1 delays pongs instead of room updates.
// RAX_TEST_GUEST=1 uses a trial seat with no signed-in account.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { ROUTE_PROBE } from '../direct.mjs';

const app = createRaxServer({
  prefix:'/rax', oneRoom:true, guests:false, origins:['aesthetic.computer'],
  verifyIdentity:async () => ({handle:'pilot',sub:'local-pilot'}),
  listHandles:async () => [], resolveHandleColors:async () => null,
});
const edgeFirst = process.env.RAX_TEST_EDGE_FIRST === '1';
const pingOnly = process.env.RAX_TEST_PING_ONLY === '1';
const guest = process.env.RAX_TEST_GUEST === '1';
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const local = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:'chrome', args:['--disable-3d-apis','--mute-audio']});
  const page = await browser.newPage({viewport:{width:480,height:300},serviceWorkers:'block'});
  const errors = [];
  let loads = 0;
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  page.on('domcontentloaded', () => loads++);
  await page.route(/^https:/, route=>route.abort());
  // Supply the public origin to the real route chooser. The test
  // WebSocket below redirects both choices back to this local server.
  await page.route('**/direct.mjs*', async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace('export const gameSocket = gameRoutes();', `
      const open = gameRoutes();
      export function gameSocket(input) {
        const url = new URL('wss://aesthetic.computer'+input.pathname+input.search);
        return open(url, {where:{host:url.host}});
      }
    `);
    await route.fulfill({response,body});
  });
  await page.addInitScript(({local,edgeFirst,guest}) => {
    if (!guest) window.acTOKEN = 'pilot';
    window.calls = [];
    window.WebSocket = class extends WebSocket {
      constructor(input, protocols) {
        const url = new URL(input);
        if (url.pathname !== '/rax/play') throw Error('unexpected socket ' + url.pathname);
        if (edgeFirst && !calls.length && url.host === 'ca.rax.ac') throw Error('route unavailable');
        super('ws://'+local+url.pathname+url.search, protocols);
        this.logical = url.href;
        calls.push([url.host,protocols || 'game']);
      }
      get url() { return this.logical; }
    };
  },{local,edgeFirst,guest});
  const seated = () => page.waitForFunction(guest => {
    const state = window.rax?.state();
    return state?.connected && state.you.seated && (guest ? window.raxDebug?.().trial : state.you.handle === 'pilot');
  },guest,{timeout:15000});
  await page.goto('http://'+local+'/rax/?debug',{waitUntil:'domcontentloaded'});
  await seated();
  await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().tick > 10);
  const [key, before] = [...app.rooms.entries()].find(([,r])=>r.clients.size);
  const [first] = before.clients.keys();
  const originalSeat = before.match.seats.find(Boolean);
  const send = first.send.bind(first);
  // The socket never goes quiet. Delay just the pings or age just the
  // room pictures. Both should lead to a measured switch.
  first.send = (data,...rest) => {
    if (pingOnly && typeof data === 'string' && data.startsWith('{"type":"pong"'))
      return setTimeout(() => { if (first.readyState === 1) send(data,...rest); }, 2000).unref();
    if (!pingOnly && typeof data === 'string' && data.startsWith('{"type":"snapshot"')) {
      const frame = JSON.parse(data);
      frame.epoch -= 2000;
      data = JSON.stringify(frame);
    }
    send(data,...rest);
  };
  await page.waitForFunction(()=>calls.length >= 3,null,{timeout:10000});
  await seated();
  await page.waitForFunction(()=>window.raxDebug?.().pending < 12);
  const paths = await page.evaluate(()=>calls);
  const direct = 'ca.rax.ac', edge = 'aesthetic.computer';
  const [source,target] = edgeFirst ? [edge,direct] : [direct,edge];
  assert.deepEqual(paths,[[source,'game'],[target,ROUTE_PROBE],[target,'game']]);
  assert.equal(await page.evaluate(()=>raxDebug().route),edgeFirst?'direct':'edge');
  assert.notEqual(await page.evaluate(()=>rax.state().notice),'SWITCHING ROUTE');
  assert.equal(loads,1);
  const room = app.rooms.get(key);
  assert.ok(room === before, 'the last player switching routes must not reset the room');
  assert.equal(room.clients.size,1);
  assert.ok(!room.clients.has(first));
  assert.equal(room.match.seats.filter(Boolean).length,1);
  const seat = room.match.seats.find(Boolean), ack = seat.ack;
  assert.ok(seat === originalSeat, 'the server handed over the existing body');
  await page.evaluate(()=>rax.move({fwd:1,seconds:0.35}));
  assert.ok(seat.ack>ack);
  await page.waitForFunction(async route => {
    const {pages} = await (await fetch('/rax/wire?rows=0')).json();
    return pages.some(p => p.route === route && p.after === 'rerouted');
  }, edgeFirst ? 'direct' : 'edge', {polling:500,timeout:12000});
  assert.equal(await page.evaluate(()=>calls.length),3);
  assert.deepEqual(errors,[]);
  console.log('Route changed, one page, one seat, movement acknowledged', paths);
} finally {
  await browser?.close();
  await app.close();
}
