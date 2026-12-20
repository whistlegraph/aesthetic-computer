import assert from 'node:assert/strict';
import { once } from 'node:events';
import test from 'node:test';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, HOME_ROOM } from '../world.mjs';
import { tide, SEA_PERIOD, WASH_AT } from '../bowl-ship.mjs';
import { LocalBowlPaint, PAINT_TILE } from '../bowl-paint.mjs';
import { openBowl, loadBowl } from '../bowl-stream.mjs';
import { padMounts } from '../bell-grip.mjs';
import { glowStones, underLight } from '../glow-stones.mjs';

async function until(check) {
  const deadline = Date.now() + 5000;
  while (!check()) {
    assert.ok(Date.now() < deadline, 'timed out waiting for room state');
    await delay(10);
  }
}

test('movement acknowledgements and other clients keep up while a paint batch is in flight', async () => {
  const app = createRaxServer({ guests: true, listHandles: async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    function connect(watch, holdPaint = false, smooth = false) {
      const url = new URL(`ws://127.0.0.1:${app.server.address().port}/play`);
      url.search = new URLSearchParams({ room: HOME_ROOM, protocol: PROTOCOL, watch: watch ? '1' : '0' });
      const ws = new WebSocket(url, { autoPong: false });
      sockets.push(ws);
      const peer = { ws, holdPaint, receipts: 0, tiles: new Map(), resets: 0, tick: 0, ack: 0 };
      ws.on('ping', data => {
        if (data.toString().startsWith('paint:')) {
          peer.receipts++;
          if (peer.holdPaint) { peer.heldPing = data; return; }
        }
        ws.pong(data);
      });
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'welcome' || msg.type === 'role') peer.seat = msg.seat;
        if (msg.type === 'snapshot') {
          peer.tick = msg.tick;
          peer.ack = msg.acks[peer.seat];
        }
        if (msg.type === 'bowl-paint') {
          if (msg.reset) { peer.tiles.clear(); peer.resets++; }
          if (msg.reset && smooth) ws.send(JSON.stringify({type:'bowl-wash-ready'}));
          if (msg.wash) {
            peer.wash = msg.wash;
            for (const id of msg.wash.ids) peer.tiles.set(id,msg.wash.revision);
          }
          if (msg.tiles.length) peer.paintAck = msg.ack;
          if (msg.snapshot) peer.snapshot = msg.snapshot;
          for (const [id, rev] of msg.tiles) peer.tiles.set(id, rev);
        }
      });
      return peer;
    }
    const fast = connect(true);
    await until(() => fast.tick > 0);
    const match = app.rooms.get(HOME_ROOM).match, map = match.bowlPaint;
    // Exercise the launch bowl with a controlled tide, even when the test
    // runtime defaults to the full stage.
    const now = Date.now()/1000, nextWash = now - tide(now).age + SEA_PERIOD + WASH_AT;
    let seconds = nextWash - 1;
    match.now = () => seconds*1000;

    for (let x = 0; x < PAINT_TILE * 8; x++)
      for (let y = 0; y < PAINT_TILE; y++) map.pixel(x, y, 0x334455, 255);
    map.finish();

    const player = connect(false, true, true);
    await until(() => player.receipts && player.seat >= 0);
    assert.equal(player.tiles.size, 1);
    const tick = player.tick;
    player.ws.send(JSON.stringify({ type: 'input', commands: [{ seq: 1, fwd: 1, right: 0, yaw: 0, pitch: 0 }] }));
    await until(() => player.ack === 1 && player.tick >= tick + 6 && fast.tiles.size >= 8);
    assert.equal(player.receipts, 1);
    assert.equal(player.tiles.size, 1);

    // A complete bowl is available before even the first paint pong. A
    // second joiner can ignore this route and still get every tile as before.
    const url = 'http://127.0.0.1:' + app.server.address().port + player.snapshot;
    const response = await fetch(url);
    assert.equal(response.headers.get('content-encoding'), 'gzip');
    const local = new LocalBowlPaint();
    const restored = local.restore(await response.json());
    assert.equal(restored, map.revision);
    assert.equal(local.tiles.size, 8);
    for (const [id, tile] of map.tiles) assert.deepEqual(local.tiles.get(id).bytes, tile.bytes);
    assert.equal(player.receipts, 1);

    // An already sent tile changes while the rest of the map is still pending.
    map.pixel(0, 0, 0xff00ff, 255);
    map.finish();
    const revision = map.tiles.get(0).rev;
    player.ws.send(JSON.stringify({ type: 'bowl-restored', snapshot: player.snapshot, revision: restored }));
    player.holdPaint = false;
    player.ws.pong(player.heldPing);
    await until(() => player.tiles.get(0) === revision);
    assert.equal(player.tiles.size, 1, 'restored tiles were skipped, only the changed tile arrived');
    assert.equal(player.paintAck,1);
    assert.equal(player.resets, 1);
    // Joining rebuilds the room solids, so select the ship after both joins.
    if (!match.slab?.ship) match.slab = {...match.slab,ship:true};
    await until(() => match.lastWash !== undefined);
    seconds = nextWash + .1;
    await until(() => map.tiles.get(0).rev > revision);
    const aged = map.tiles.get(0).rev;
    await until(() => [player, fast].every(peer => peer.tiles.get(0) === aged && peer.tiles.get(7) === aged));
    assert.equal(player.resets, 1);
    assert.equal(fast.resets, 1);
    assert.equal(player.tiles.size, 8);
    assert.deepEqual(player.wash,{revision:aged,ids:[0,1,2,3,4,5,6,7]});
    assert.equal(player.receipts,3,'one packet for the entire wash after the initial tile and edit');
    assert.equal(fast.wash,undefined,'older clients still receive full tiles');
    const arriving = connect(true);
    await until(() => arriving.tiles.get(0) === aged && arriving.tiles.get(7) === aged);
    match.cleanBowl();
    await until(() => player.resets === 2 && fast.resets === 2);
    assert.equal(player.tiles.size, 0);
    assert.equal((await fetch(url)).status, 404);
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
  }
});

test('live strokes pass an unacknowledged bulk tile and legacy viewers still converge', async () => {
  const app = createRaxServer({ guests:true, listHandles:async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    function watch(live) {
      const url = new URL('ws://127.0.0.1:' + app.server.address().port + '/play');
      url.search = new URLSearchParams({room:HOME_ROOM, protocol:PROTOCOL, watch:'1'});
      const ws = new WebSocket(url, {autoPong:false});
      sockets.push(ws);
      const view = {paint:new LocalBowlPaint(), strokes:[], batches:0};
      ws.on('ping', data => {
        if (live && data.toString().startsWith('paint:') && !view.ping) view.ping = data;
        else ws.pong(data);
      });
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'bowl-paint') {
          view.batches++;
          for (const row of msg.tiles) view.paint.apply(row);
          if (live && msg.reset) {
            ws.send(JSON.stringify({type:'bowl-wash-ready', strokes:true}));
            ws.ping('ready');
          }
        }
        if (msg.type === 'paint-stroke') {
          view.strokes.push(msg);
          view.paint.applyStroke(msg);
        }
      });
      ws.on('pong', () => { view.ready = true; });
      return {ws, view};
    }
    const {ws, view} = watch(true), legacy = watch(false).view;
    await until(() => view.ping && view.ready && legacy.batches);
    const map = app.rooms.get(HOME_ROOM).match.bowlPaint;
    const a = {x:0, z:0, pressure:.7}, b = {...a, x:.5};
    map.spray(null, a, 0xff3300, 12, 3);
    map.spray(a, b, 0x0044ff, 13, 3);
    map.chalk(b, {...b, z:.4}, 0x55ff55, 2);
    await until(() => view.strokes.length === 3);
    assert.equal(view.batches, 1);
    assert.deepEqual(view.strokes.map(m => m.stroke[0]), ['spray','spray','chalk']);
    const matches = paint => [...map.tiles].every(([id,t]) => paint.tiles.get(id)?.rev === t.rev);
    assert.ok(matches(view.paint));
    // A tile modified outside the brush stream must come back in full.
    map.pixel(512,512,0x112233,255);
    map.finish();
    map.spray(null, a, 0x00ff00, 14, 3);
    await until(() => view.strokes.length === 4);
    assert.ok(!matches(view.paint));
    ws.pong(view.ping);
    await until(() => matches(view.paint) && matches(legacy.paint));
    // A fan landing on the walkway changes the light at a player's feet
    // identically for a viewer replaying the stroke and one receiving RGBA.
    const pads=padMounts(), key=pads[0];
    key.held=1;
    const spill=paint=>{
      const rgb=[0,0,0];
      assert.ok(underLight(rgb,glowStones()(2,pads,0,paint),key.x,key.y+.3,key.z));
      return rgb;
    };
    const dry=spill(view.paint);
    map.spray(null,{x:key.x,z:key.z,pressure:.65,size:2,fan:1,angle:0},0x1030ff,63,7.5);
    await until(()=>matches(view.paint) && matches(legacy.paint));
    assert.ok(spill(view.paint)[2]>dry[2]);
    assert.deepEqual(spill(view.paint),spill(legacy.paint));
    assert.equal(legacy.strokes.length, 0);
    for (const [id,t] of map.tiles) for (const peer of [view,legacy])
      assert.deepEqual(peer.paint.tiles.get(id).bytes, t.bytes);
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
  }
});

test('bare clients skip platform paint, keep live bowl edits and can request the full stage again', async () => {
  const app = createRaxServer({ guests:true, listHandles:async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    function watch(platform) {
      const url = new URL('ws://127.0.0.1:' + app.server.address().port + '/play');
      url.search = new URLSearchParams({room:HOME_ROOM, protocol:PROTOCOL, watch:'1'});
      const ws = new WebSocket(url);
      sockets.push(ws);
      const view = { bowl:0, platform:0, resets:0, ticks:0, tiles:new Map(), strokes:0 };
      view.configure = enabled => {
        ws.send(JSON.stringify({type:'bowl-wash-ready', strokes:true, platform:enabled}));
        ws.ping('ready');
      };
      ws.on('pong', () => { view.ready = true; });
      ws.on('message', raw => {
        const m = JSON.parse(raw);
        if (m.type === 'snapshot') view.ticks++;
        if (m.type === 'bowl-paint') {
          if (m.reset && platform !== undefined) view.configure(platform);
          view.bowl += m.tiles.length;
        }
        if (m.type === 'platform-paint') {
          if (m.reset) { view.resets++; view.tiles.clear(); }
          view.platform += m.tiles.length;
          for (const [id,rev] of m.tiles) view.tiles.set(id,rev);
        }
        if (m.type === 'paint-stroke' && m.platform) view.strokes++;
      });
      return view;
    }
    const bare = watch(false), legacy = watch(), full = watch(true);
    await until(() => bare.ready && full.ready && legacy.resets);
    const {bowlPaint, platformPaint} = app.rooms.get(HOME_ROOM).match;
    const before = bare.resets, tick = bare.ticks;
    for (let i=0; i<16; i++) platformPaint.pixel(i*PAINT_TILE, 0, 0x112233, 255);
    platformPaint.finish();
    bowlPaint.pixel(512,512,0xffffff,255);
    bowlPaint.finish();
    await until(() => bare.bowl && bare.ticks>tick && full.tiles.size===16 && legacy.tiles.size===16);
    platformPaint.spray(null, {x:0,z:0,pressure:.7}, 0xff3300, 12, 3);
    await until(() => full.strokes && legacy.tiles.size>16);
    assert.equal(bare.platform,0);
    assert.equal(bare.strokes,0);
    bare.configure(true);
    await until(() => bare.resets>before && bare.tiles.size===platformPaint.tiles.size);
    for (const [id,tile] of platformPaint.tiles) assert.equal(bare.tiles.get(id),tile.rev);
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
  }
});

// Exercise the actual client download with the same prefixed socket and
// HTTP URLs used under Lith. Only the test server delays or loses pages.
async function streamingRoom(t, intercept, interceptPreview) {
  const app = createRaxServer({prefix:'/rax', guests:true, listHandles:async () => []});
  const view = {rows:[], washes:[], resets:0};
  const sockets = [];
  t.after(async () => {
    view.transfer?.abort();
    for (const socket of sockets) socket.terminate();
    await app.close();
  });
  await app.ready;
  // The server measures request time in a wrapper around app.handle.
  // Intercept that listener so each download has only one response.
  const [serve]=app.server.listeners('request');
  app.server.removeListener('request',serve);
  app.server.on('request', (req, res) => {
    if (req.url.includes('/preview/') && interceptPreview?.(res)) return;
    const page = /\/page\/(\d+)\//.exec(req.url);
    if (page && intercept(Number(page[1]), res)) return;
    void serve(req, res);
  });
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port + '/rax';
  const url = 'ws://' + host + '/play?room=' + HOME_ROOM + '&protocol=' + PROTOCOL + '&watch=1';
  const seed = new WebSocket(url);
  sockets.push(seed);
  await once(seed, 'message');
  const match = app.rooms.get(HOME_ROOM).match, map = match.bowlPaint;
  match.now = () => Date.UTC(2026, 11, 13, 0, 0, 45);
  for (const col of [-3, 1, 7]) for (let x = 0; x < 4; x++)
    map.pixel((col+x) * PAINT_TILE, 0, 0xf00080 + x * 8, 255);
  map.finish();
  const ws = new WebSocket(url + '&paint=surface');
  sockets.push(ws);
  ws.on('message', raw => {
    const msg = JSON.parse(raw);
    if (msg.type !== 'bowl-paint') return;
    if (msg.reset) {
      view.resets++;
      view.transfer?.abort();
      view.transfer = new AbortController();
      view.paint = openBowl(view.paint, msg.snapshot);
      view.offer = msg;
    }
    if (msg.wash) { view.washes.push(msg.wash); view.paint.applyWash(msg.wash); }
    for (const row of msg.tiles) { view.rows.push(row[0]); view.paint.apply(row); }
    if (msg.reset) view.done = loadBowl(ws, view.paint, msg, view.transfer.signal);
  });
  await until(() => view.resets);
  return {match, map, view, base:new URL('./', 'http://' + host + view.offer.snapshot)};
}

function samePixels(paint, map) {
  assert.equal(paint.tiles.size, map.tiles.size);
  for (const [id, tile] of map.tiles) {
    assert.equal(paint.tiles.get(id).rev, tile.rev, 'revision of tile ' + id);
    assert.deepEqual(paint.tiles.get(id).bytes, tile.bytes, 'pixels of tile ' + id);
  }
}

test('regions sharpen independently, preserving an edit and a wave during download', async t => {
  const release = new Map();
  const {match, map, view} = await streamingRoom(t, (index, res) => {
    const end = res.end.bind(res);
    res.end = bytes => { release.set(index, () => end(bytes)); return res; };
  });
  await until(() => release.size === 3);
  assert.equal(view.paint.tiles.size, 12);
  assert.ok([...view.paint.tiles.values()].every(tile => tile.rev === 0));
  release.get(1)();
  await until(() => view.paint.tiles.get(1).rev === 1);
  release.get(2)();
  await until(() => view.paint.tiles.get(7).rev === 1);
  assert.equal(view.paint.tiles.get(0).rev, 0, 'slow region still shows the preview');
  assert.equal(view.paint.restoredThrough, undefined);
  assert.equal(view.paint.detail.tiles.size, 8);
  map.pixel(0, 0, 0x11ddff, 255);
  map.finish();
  await until(() => view.paint.tiles.get(0).rev === map.revision);
  assert.deepEqual(view.paint.tiles.get(0).bytes, map.tiles.get(0).bytes);
  match.cleanBowl({wave:true});
  await until(() => view.washes.length === 1);
  for (const id of [0, 1, 2, 3, 4])
    assert.ok(view.washes[0].ids.includes(id), 'the live edit and confirmed region can wash right away');
  assert.equal(view.paint.detail, null, 'the wave owns the second layer');
  release.get(0)();
  await view.done;
  await until(() => view.washes.length === 2);
  const washed = view.washes.flatMap(wash => wash.ids);
  assert.equal(washed.length, map.tiles.size);
  assert.deepEqual(new Set(washed), new Set(map.tiles.keys()), 'the room ages each tile exactly once');
  samePixels(view.paint, map);
  assert.deepEqual(view.rows, [0], 'unchanged tiles never compete with movement on the socket');
});

test('a corrupt page retries in isolation and the socket repairs only a missing page', async t => {
  const attempts = [0, 0, 0];
  let previews = 0;
  const {map, view} = await streamingRoom(t, (index, res) => {
    attempts[index]++;
    if (index === 1) return res.writeHead(503).end();
    if (index === 2 && attempts[index] === 1) return res.writeHead(200).end('short');
  }, res => ++previews === 1 && res.writeHead(503).end());
  await view.done;
  assert.equal(previews, 2);
  assert.deepEqual(attempts, [1, 2, 2]);
  await until(() => view.rows.length === 4);
  assert.deepEqual(view.rows, [1, 2, 3, 4]);
  samePixels(view.paint, map);
});

test('cleaning during a page request aborts the old painting and invalidates its addresses', async t => {
  let release;
  const {match, view, base} = await streamingRoom(t, (index, res) => {
    if (index !== 2) return;
    const end = res.end.bind(res);
    res.end = bytes => { release = () => end(bytes); return res; };
  });
  await until(() => release);
  const old = view.done;
  assert.equal(view.paint.tiles.size, 12);
  const preview = new URL('preview/' + match.bowlPaint.revision, base);
  const page = new URL('page/0/' + view.offer.pages[0][1], base);
  const response = await fetch(page);
  assert.match(response.headers.get('cache-control'), /private, .*immutable/);
  await response.arrayBuffer();
  match.bowlPaint.pixel(1, 0, 0xffffff, 255);
  match.bowlPaint.finish();
  const changed = await fetch(page);
  assert.equal(changed.headers.get('cache-control'), 'no-store');
  await changed.arrayBuffer();
  match.cleanBowl();
  await until(() => view.resets === 2);
  release();
  await old;
  assert.equal(view.paint.tiles.size, 0);
  assert.equal(view.paint.restoredThrough, undefined);
  for (const url of [preview, page]) assert.equal((await fetch(url)).status, 404);
});

test('a pre-upgrade tab sees the same bank mark through its old grid until it reloads', async t => {
  const app = createRaxServer({guests:true,listHandles:async()=>[]});
  const sockets = [];
  t.after(async () => { for (const ws of sockets) ws.terminate(); await app.close(); });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:'+app.server.address().port;
  const watch = version => {
    const ws = new WebSocket('ws://'+host+'/play?room='+HOME_ROOM+'&protocol='+PROTOCOL+'&watch=1&paint='+version);
    sockets.push(ws);
    return ws;
  };
  const current = watch('surface');
  await once(current,'message');
  const match=app.rooms.get(HOME_ROOM).match, map=match.bowlPaint;
  match.now=()=>Date.UTC(2026,11,13,0,0,45);
  for (let x=0; x<420; x+=32) map.pixel(x,512,0x123456,255);
  const p={x:13.52,z:0};
  map.line(p,p,.16,0xff4400,255);
  const old = watch('pages'), seen = new LocalBowlPaint(), strokes = [];
  let offer;
  old.on('message',raw=>{
    const msg=JSON.parse(raw);
    if (msg.type==='paint-stroke' || msg.wash) strokes.push(msg);
    if (msg.type!=='bowl-paint') return;
    if (msg.reset) {
      offer=msg;
      old.send(JSON.stringify({type:'bowl-wash-ready',strokes:true}));
    }
    for (const row of msg.tiles) seen.apply(row);
  });
  await until(()=>offer);
  assert.ok(!offer.pages && !offer.surface);
  const response=await fetch('http://'+host+offer.snapshot);
  assert.match(response.headers.get('content-type'),/application\/json/);
  const rows=await response.json();
  assert.ok(rows.every(([id])=>id<1444));
  const revision=seen.restore(rows);
  old.send(JSON.stringify({type:'bowl-restored',snapshot:offer.snapshot,revision}));
  const u=Math.floor((14+p.x)*1024/28), id=16*32+Math.floor(u/32), i=4*(u&31);
  assert.equal(seen.tiles.get(id).bytes[i],255);
  map.spray(null,p,0x22ffaa,7,2);
  await until(()=>seen.tiles.get(id).rev===map.revision);
  assert.ok(seen.tiles.get(id).bytes[i+1]>100);
  match.cleanBowl({wave:true});
  await until(()=>seen.tiles.get(id).rev===map.revision);
  assert.deepEqual(strokes,[],'v1 receives pixels instead of replaying v2 strokes or washes');
});
