import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';
import { StageActions } from '../stage-actions.mjs';

// Use the shipped bowl with the real game stones.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { createRaxServer } = await import('../server.mjs');
const { CFG, PROTOCOL, STAGE, STAGE_HALF, SWIM_TICKS, SINK_TICKS, spawn } = await import('../world.mjs');
const { WALK } = await import('../bowl-walk.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { RACK } = await import('../raxette.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

test('only public actions survive a seat change, with a bound on age and count', () => {
  const feed = new StageActions();
  const members = [{handle:'Peach', owner:'private'}, {name:'private'}];
  const room = {members, match:{seats:[{}, {}], items:new Map([['untrusted text', {kind:'shoot', rail:true}]])}};
  feed.record(room, 'pickup', {seat:0, item:'untrusted text'}, 100);
  feed.record(room, 'throw', {seat:0, item:'untrusted text'}, 100);
  feed.record(room, 'frag', {seat:1, attacker:0}, 100);
  feed.record(room, 'frag', {seat:-1, attacker:0, far:true}, 101);
  feed.record(room, 'gib', {seat:0, zombie:true}, 102);
  feed.record(room, 'shot', {seat:0}, 103);
  members[0].handle = 'replacement';
  assert.deepEqual(feed.read(room, 3100).recent, [
    {id:100, who:'@peach', type:'pickup', detail:'railgun'},
    {id:101, who:'@peach', type:'throw', detail:'railgun'},
    {id:102, who:'guest 2', type:'death', other:'@peach'},
  ]);
  assert.deepEqual(feed.read(null, 13000).recent, []);
  for (let i = 0; i < 20; i++) {
    feed.record(room, 'paint', {seat:0, detail:'chalk'}, 13100+i);
    feed.record(room, 'bop', {attacker:0, seat:1}, 13100+i);
  }
  assert.deepEqual(feed.read(room, 13200).recent, [
    {id:13100, who:'@replacement', type:'paint', detail:'chalk'},
    {id:13101, who:'@replacement', type:'bop', other:'guest 2'},
  ]);
  for (let i = 0; i < 100; i++) feed.record(room, 'pickup', {seat:1, bell:0}, 14000+i);
  const {recent} = feed.read(room, 15000);
  assert.equal(recent.length, 48);
  assert.deepEqual(recent.at(-1), {id:14099, who:'guest 2', type:'pickup', detail:'bell'});
});

test('the optional people feed reports accepted play even between two polls', {timeout:10000}, async t => {
  const app = createRaxServer({oneRoom:true, guests:true, listHandles:async () => []});
  const sockets = [];
  t.after(async () => {
    for (const ws of sockets) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.clock.stepping(true);
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  const people = async (suffix = '?actions=1') => (await fetch('http://' + host + '/people' + suffix)).json();
  assert.equal((await people('')).actions, undefined);
  assert.deepEqual((await people()).actions, {recent:[], down:[], scheme:null});
  async function join() {
    const ws = new WebSocket('ws://' + host + '/play?room=' + STAGE + '&protocol=' + PROTOCOL);
    sockets.push(ws);
    ws.on('message', raw => {
      const p = JSON.parse(raw);
      if (p.type === 'welcome') ws.emit('joined', p.seat);
    });
    const [seat] = await once(ws,'joined');
    assert.ok(seat >= 0);
    return seat;
  }
  const seat = await join(), m = app.rooms.get(STAGE).match;
  const place = (i, button) => {
    const scale = 1 - 2.65/Math.hypot(button.x,button.z);
    const x = button.x*scale, z = button.z*scale;
    Object.assign(m.seats[i].player, {x,z,y:CFG.eyeHeight+bowlHeight(x,z,STAGE_HALF),
      onGround:true, skyEntry:false, alive:true});
  };
  place(seat, OBBY_BUTTON);
  assert.equal(m.pressStone('obby', seat, 999), false);
  assert.ok(m.pressStone('obby', seat, 0));
  m.setLoot(['test-wings']);
  const wings = m.items.get('test-wings');
  Object.assign(wings, {x:m.seats[seat].player.x, y:m.seats[seat].player.y-CFG.eyeHeight, z:m.seats[seat].player.z});
  assert.ok(m.takeWings(seat));
  m.damage(seat, 100, -1, true);
  const {actions} = await people();
  assert.equal(actions.scheme, 'obby');
  assert.deepEqual(actions.down, ['guest 1']);
  assert.deepEqual(actions.recent.map(({id, ...event}) => event), [
    {who:'guest 1', type:'start', detail:'obby'},
    {who:'guest 1', type:'pickup', detail:'butterfly-wings'},
    {who:'guest 1', type:'death', detail:'fall'},
  ]);
  assert.deepEqual((await people()).actions.recent, actions.recent);
  m.obby = null;
  m.setLoot([]);
  m.seats[seat].player = {...spawn(seat), x:WALK.outer+5, z:0, y:-1, onGround:false,
    swimming:true, seaTicks:SWIM_TICKS+SINK_TICKS-1};
  m.input(seat,[{seq:1, yaw:0, pitch:15, fwd:0, right:0, buttons:0}]);
  m.step();
  assert.equal(m.seats[seat].player.drowned, true);
  assert.equal((await people()).actions.recent.at(-1).detail, 'water');
  const other = await join();
  m.phase = 'playing';
  m.seats[seat].player = spawn(seat);
  place(seat, RACK);
  place(other, RACK);
  assert.ok(m.pressStone('saber', seat));
  assert.ok(m.pressStone('saber', other));
  assert.deepEqual((await people()).actions.recent.slice(-2).map(e => [e.who,e.type,e.detail]),
    [['guest 1','start','saber'], ['guest 2','join','saber']]);
});
