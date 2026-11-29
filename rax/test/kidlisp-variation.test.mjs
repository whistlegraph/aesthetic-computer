import test from 'node:test';
import assert from 'node:assert/strict';
import { EventEmitter } from 'node:events';
import { Builders } from '../builders.mjs';
import { kidlispPublisher } from '../kidlisp-code.mjs';
import { parentCode } from '../../system/netlify/functions/store-kidlisp.mjs';

// "please make $6q8 more detailed", typed at the prompt: the page sends a
// `kidlisp-mod` that names the code. No network here: the source fetch, the
// builder (Aesel) and the KidLisp store are all stood in for.
const STORED = { '6q8': '; rings\n(wipe "navy")\n(circle 40 40 20)' };
function rig({ guest = false } = {}) {
  const sent = [], screens = [], walls = [], posts = [];
  const store = { addScreen: async (room, s) => screens.push([room, s]), setWall: async (...a) => walls.push(a), walls: () => ({ north: 'roz', west: 'bop' }) };
  const rooms = new Map([['pod', { match: { seats: [] }, sessions: new Map() }]]);
  // The real publisher, over a store that answers as AC's does.
  const publish = kidlispPublisher({ fetch: async (_url, init) => {
    const body = JSON.parse(init.body);
    posts.push(body);
    return { ok: true, json: async () => ({ code: body.source === STORED['6q8'] ? '6q8' : 'new1', cached: false }) };
  } });
  const builders = new Builders({ token: 't'.repeat(32), store, rooms, publish, send: (to, m) => sent.push([to, m]) });
  builders.broadcast = () => {};
  builders.source = async (code) => STORED[code];
  const worker = Object.assign(new EventEmitter(), { ping() {}, terminate() {} });
  builders.attach(worker);
  const client = { readyState: 1 };
  const ask = (input) => builders.requestKidlisp(client, 'pod', 'jeffrey', input, { guest, fades: 0, screen: { x: 2, z: 5, yaw: 90 } });
  // What the builder answers with, and the server's work on it awaited.
  const answer = async (message) => {
    worker.emit('message', JSON.stringify(message));
    for (let n = 0; n < 20; n++) await new Promise((r) => setImmediate(r));
  };
  const said = () => sent.filter(([to]) => to === client).map(([, m]) => m);
  // (Jobs still running are dropped first: a builder that leaves holds them for a minute.)
  const done = () => { for (const j of builders.jobs.values()) clearTimeout(j.timer); builders.jobs.clear(); worker.emit('close'); };
  return { builders, sent, screens, walls, posts, worker, ask, answer, said, done };
}

test('a sentence that names a $code becomes a new code with that parent, stood up as a screen', async () => {
  const r = rig();
  await r.ask({ type: 'kidlisp-mod', code: '6q8', prompt: 'please make $6q8 more detailed', rid: 'a1' });
  const build = r.sent.find(([to, m]) => to === r.worker && m.type === 'build')[1];
  assert.equal(build.kind, 'kidlisp');
  assert.equal(build.source, STORED['6q8']); // the builder is given the piece itself
  assert.equal(build.prompt, 'please make $6q8 more detailed');
  assert.equal(build.meta.parent, '6q8');
  assert.equal(r.said().at(-1).type, 'build-accepted');

  await r.answer({ type: 'built', id: build.id, source: '; rings, finer\n(wipe "navy")\n(circle 40 40 20)\n(circle 40 40 10)' });
  assert.deepEqual(r.posts.at(-1).parent, '6q8'); // the store is told what it was made from
  assert.equal(r.screens.length, 1);
  const [room, screen] = r.screens[0];
  assert.equal(room, 'pod');
  assert.deepEqual([screen.code, screen.owner, screen.x, screen.z, screen.yaw], ['new1', 'jeffrey', 2, 5, 90]);
  assert.equal(r.walls.length, 0); // no wall is changed
  const result = r.said().at(-1);
  assert.deepEqual([result.type, result.kidlisp, result.parent, result.rid, result.error], ['build-result', 'new1', '6q8', 'a1', undefined]);
  assert.equal(r.builders.jobs.size, 0);
  r.done();
});

test('a code the store does not have is refused in words, and no builder is asked', async () => {
  const r = rig();
  await r.ask({ type: 'kidlisp-mod', code: 'zzz9', prompt: 'make $zzz9 slower', rid: 'a2' });
  const result = r.said().at(-1);
  assert.equal(result.type, 'build-result');
  assert.equal(result.error, 'Unknown $zzz9');
  assert.equal(result.rid, 'a2');
  assert.equal(r.sent.some(([to, m]) => to === r.worker && m.type === 'build'), false);
  assert.equal(r.builders.jobs.size, 0);
  r.done();
});

test('what is not a code is refused the same way', async () => {
  const r = rig();
  await r.ask({ type: 'kidlisp-mod', code: { $gt: '' }, prompt: 'more' });
  assert.match(r.said().at(-1).error, /Name a \$code/);
  r.done();
});

test('source that comes back unchanged is no new version', async () => {
  const r = rig();
  await r.ask({ type: 'kidlisp-mod', code: '6q8', prompt: 'make $6q8 better' });
  const build = r.sent.find(([to, m]) => to === r.worker && m.type === 'build')[1];
  await r.answer({ type: 'built', id: build.id, source: STORED['6q8'] });
  assert.match(r.said().at(-1).error, /left \$6q8 as it was/);
  assert.equal(r.screens.length, 0);
  r.done();
});

test('the gates hold: three jobs a player, a guest\'s day, a builder that failed', async () => {
  const r = rig({ guest: true });
  for (let n = 0; n < 3; n++) await r.ask({ type: 'kidlisp-mod', code: '6q8', prompt: 'more of $6q8' });
  await r.ask({ type: 'kidlisp-mod', code: '6q8', prompt: 'more of $6q8' });
  assert.match(r.said().at(-1).error, /already making 3 things/);
  assert.equal(r.builders.guestRemaining('jeffrey'), r.builders.guestRemaining('nobody') - 3); // each one accepted was counted
  const build = r.sent.find(([to, m]) => to === r.worker && m.type === 'build')[1];
  await r.answer({ type: 'build-error', id: build.id, error: 'Aesel returned no KidLisp.' });
  assert.equal(r.said().at(-1).error, 'Aesel returned no KidLisp.');
  r.builders.guestBuilds.set('jeffrey', { day: new Date().toISOString().slice(0, 10), count: 1e6 });
  await r.ask({ type: 'kidlisp-mod', code: '6q8', prompt: 'more of $6q8' });
  assert.match(r.said().at(-1).error, /Guest braincells spent/);
  r.done();
});

test('a wall is still changed as it was: its own code read, the wall set, no parent', async () => {
  const r = rig();
  STORED.roz = '(wipe "red")';
  await r.ask({ type: 'kidlisp-mod', face: 'north', prompt: 'make it blue' });
  const build = r.sent.find(([to, m]) => to === r.worker && m.type === 'build')[1];
  assert.equal(build.source, '(wipe "red")');
  await r.answer({ type: 'built', id: build.id, source: '(wipe "blue")' });
  assert.equal('parent' in r.posts.at(-1), false);
  assert.deepEqual(r.walls, [['pod', 'north', 'new1']]);
  assert.equal(r.screens.length, 0);
  assert.equal(r.said().at(-1).face, 'north');
  r.done();
});

// The store's own reading of `parent` (system/netlify/functions/store-kidlisp.mjs).
test('the store takes a parent with or without its $, and nothing else', () => {
  assert.equal(parentCode('6q8'), '6q8');
  assert.equal(parentCode('$6q8'), '6q8');
  assert.equal(parentCode(' $Ab12 '), 'Ab12');
  for (const none of [undefined, null, '']) assert.equal(parentCode(none), null);
  for (const bad of ['$', 'a', '$$6q8', '6q8; drop', 'x'.repeat(17), 7, { $ne: null }, ['6q8']]) assert.equal(parentCode(bad), false);
});
