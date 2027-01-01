// 👻 The Roblox room's people as ghosts here, and ours there: bodies traded as slots and numbers (ghosts.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { GHOSTS, sameSecret, readPost, bowlOpen, webBodies, createGhosts, ahead, Shades, GHOST_BODY } from '../ghosts.mjs';
import { browserModules } from '../browser-modules.mjs';
import { CFG, STAGE } from '../world.mjs';
import { createRaxServer } from '../server.mjs';

const body = (slot = 0, ...rest) => [slot, 1, 0, 2, 3, 0, -4, 90, ...rest].slice(0, 8);
const post = (bodies = [body()], more = {}) => ({ server: '0a1b2c3d', at: 1798845146070, bodies, ...more });

test('the secret is the whole secret and nothing near it', () => {
  assert.equal(sameSecret('s3cret', 's3cret'), true);
  for (const bad of ['', 's3cre', 's3cret ', 'S3cret', 's3cres', 's3crets3cret', undefined, null, 42, ['s3cret']]) assert.equal(sameSecret(bad, 's3cret'), false);
  assert.equal(sameSecret('', ''), false, 'no secret kept: no one is let in');
  assert.equal(sameSecret(undefined, undefined), false);
});

test('a post is read whole or not at all', () => {
  assert.deepEqual(readPost(post([[3, 1.234, -0.006, 2, 3.456, 0, -4, 450.4]])), { server: '0a1b2c3d', at: 1798845146070, bodies: [[3, 1.23, -0.01, 2, 3.46, 0, -4, 90]] },
    'to the centimetre, the yaw a whole degree from 0 to 359');
  assert.deepEqual(readPost(post([[0, 0, 0, 0, 0, 0, 0, -0.2]])).bodies[0][7], 0);
  assert.deepEqual(readPost(post([])).bodies, [], 'an empty room is a post');
  assert.equal(readPost(post(Array.from({ length: GHOSTS.bodies }, (_, i) => body(i)))).bodies.length, GHOSTS.bodies);
  const wrong = {
    'too many bodies': post(Array.from({ length: GHOSTS.bodies + 1 }, (_, i) => body(i))),
    'a slot twice': post([body(1), body(1)]),
    'a slot that is not a small whole number': post([body(1.5)]),
    'a slot past 255': post([body(256)]),
    'a slot under nothing': post([body(-1)]),
    'a short body': post([[0, 1, 2, 3]]),
    'a long body': post([[0, 1, 0, 2, 3, 0, -4, 90, 7]]),
    'a name in a body': post([[0, 1, 0, 2, 3, 0, -4, '@ada']]),
    'a number as text': post([[0, '1', 0, 2, 3, 0, -4, 90]]),
    'a null': post([[0, 1, 0, 2, 3, 0, null, 90]]),
    'a place out of the world': post([[0, GHOSTS.far + 1, 0, 2, 3, 0, -4, 90]]),
    'a speed no body has': post([[0, 1, 0, 2, 3, GHOSTS.fast + 1, -4, 90]]),
    'a body that is not a list': post([{ slot: 0 }]),
    'bodies that are not a list': post({ 0: body() }),
    'no server': post([body()], { server: undefined }),
    'a server that is not eight hex': post([body()], { server: '0A1B2C3D' }),
    'a long server': post([body()], { server: '0a1b2c3d0' }),
    'no time': post([body()], { at: '1798845146070' }),
  };
  for (const [why, bad] of Object.entries(wrong)) assert.equal(readPost(bad), null, why);
  // (JSON has no way to write these, but a caller in this process could hand them over.)
  for (const n of [NaN, Infinity, -Infinity]) assert.equal(readPost(post([[0, 1, 0, 2, n, 0, -4, 90]])), null);
  for (const bad of [null, undefined, 42, 'bodies', [], [post()]]) assert.equal(readPost(bad), null);
});

test('the bowl is open only as the open raxbowl at practice', () => {
  const bowl = { competitive: false, focusedBowl: false, stageScheme: 'practice', slab: { ship: true } };
  assert.equal(bowlOpen(bowl), true);
  for (const other of [{ competitive: true }, { focusedBowl: true }, { focusedBowl: 'ice' }, { focusedBowl: 'holiday' },
    { stageScheme: 'flying-heads' }, { stageScheme: 'tower-trampoline' }, { stageScheme: null }, { slab: {} }, { slab: null }, { slab: { ship: true, ice: true } }])
    assert.equal(bowlOpen({ ...bowl, ...other }), false, JSON.stringify(other));
  assert.equal(bowlOpen(null), false);
  assert.equal(bowlOpen(undefined), false);
});

test('our bodies go as a seat\'s number and where its feet are, with no name', () => {
  const seats = [
    { player: { alive: true, x: 1.234, y: CFG.eyeHeight + 0.5, z: -2, vx: 3, vy: 0, vz: -4.005, yaw: 450, handle: '@ada', name: 'Ada', id: 'auth0|1' }, handle: '@ada' },
    null,
    { player: { alive: false, x: 0, y: CFG.eyeHeight, z: 0, yaw: 0 } },
    { player: { alive: true, x: 5, y: CFG.eyeHeight, z: 6, yaw: -90 } },
    { player: { alive: true, x: NaN, y: CFG.eyeHeight, z: 6, yaw: 0 } },
  ];
  const bodies = webBodies(seats);
  assert.deepEqual(bodies, [[0, 1.23, 0.5, -2, 3, 0, -4, 90], [3, 5, 0, 6, 0, 0, 0, 270]], 'the living, at the feet; the dead and the broken left out');
  assert.ok(bodies.flat().every(Number.isFinite), 'numbers and nothing else');
  assert.ok(!/ada|auth0|@/i.test(JSON.stringify(bodies)));
  assert.deepEqual(webBodies(undefined), []);
  // A crouched body's eye is lower, and its feet are still on the floor.
  const crouched = { alive: true, x: 0, z: 0, yaw: 0, crouchT: 1 };
  crouched.y = CFG.crouchEyeHeight;
  assert.equal(webBodies([{ player: crouched }])[0][2], 0);
});

test('a server\'s bodies are kept until it is unheard for two seconds, and a few servers at most', () => {
  let clock = 10_000;
  const ghosts = createGhosts({ secret: 'k', now: () => clock });
  assert.equal(ghosts.on, true);
  assert.equal(ghosts.allowed('k'), true);
  assert.equal(ghosts.allowed('j'), false);
  assert.deepEqual(ghosts.rows(), []);
  const before = ghosts.turn;
  assert.equal(ghosts.take(readPost(post([body(2)]))), true);
  assert.notEqual(ghosts.turn, before, 'a post is something new to tell');
  clock += 150;
  assert.deepEqual(ghosts.rows(), [[2, 1, 0, 2, 3, 0, -4, 90, 150]], 'each row: a number for the ghost, the body, and the ms since it arrived');
  assert.ok(!JSON.stringify(ghosts.rows()).includes('0a1b2c3d'), 'which server it was is not told on');
  assert.equal(ghosts.take(readPost(post([body(2), body(5)], { server: 'ffffffff' }))), true);
  assert.deepEqual(ghosts.rows().map(r => [r[0], r[8]]), [[2, 150], [258, 0], [261, 0]], 'a second server\'s slots do not meet the first\'s');
  clock += GHOSTS.gone - 150;
  const told = ghosts.turn;
  assert.deepEqual(ghosts.rows().map(r => r[0]), [258, 261], 'the first, unheard for two seconds, is gone');
  assert.notEqual(told, before);
  clock += 150;
  assert.deepEqual(ghosts.rows(), []);
  for (let i = 0; i < GHOSTS.servers; i++) assert.equal(ghosts.take(readPost(post([body()], { server: '0000000' + i }))), true);
  assert.equal(ghosts.take(readPost(post([body()], { server: 'aaaaaaaa' }))), false, 'one server too many is not kept');
  assert.equal(ghosts.take(readPost(post([], { server: '00000001' }))), true, 'one already here still is');
  assert.equal(ghosts.rows().length, GHOSTS.servers - 1);
  const full = ghosts.turn;
  ghosts.clear();
  assert.deepEqual(ghosts.rows(), []);
  assert.notEqual(ghosts.turn, full, 'their going is told once');
  const empty = ghosts.turn;
  ghosts.clear();
  assert.equal(ghosts.turn, empty, 'and not again');
  assert.equal(createGhosts({ secret: '' }).on, false);
  assert.equal(createGhosts({ secret: undefined }).allowed(undefined), false);
});

test('a body is drawn ahead along its velocity by its age, to 0.4 s and no further', () => {
  assert.deepEqual(ahead(1, 0, 2, 3, 0, -4, 0.1), [1.3, 0, 1.6]);
  assert.deepEqual(ahead(1, 0, 2, 3, 0, -4, 0), [1, 0, 2]);
  assert.deepEqual(ahead(1, 0, 2, 3, 0, -4, -5), [1, 0, 2], 'a clock that ran backwards moves nothing');
  assert.deepEqual(ahead(0, 0, 0, 10, 0, 0, 3), [10 * GHOSTS.ahead, 0, 0]);
  assert.deepEqual(ahead(0, 1, 0, 0, 5, 0, 0.2), [0, 2, 0], 'a rising body rises');
  assert.deepEqual(ahead(0, 1, 0, 0, -5, 0, 0.2), [0, 1, 0], 'a falling one is not put through a floor unknown here');
});

test('a ghost on the page starts where it should be, eases to each new sample, and goes when unheard', () => {
  const shades = new Shades();
  assert.deepEqual(shades.shown(0), []);
  shades.take([[7, 0, 0, 0, 10, 0, 0, 0, 50]], 1000); // (heard by the room 50 ms before the page got it)
  const first = shades.shown(1000).map(row => [...row]);
  assert.equal(first.length, 1);
  assert.ok(Math.abs(first[0][0] - 10 * (0.05 + GHOSTS.allow)) < 1e-9, 'ahead by its age and the allowance');
  // The same sample, told again later with its greater age, is the same moment.
  shades.take([[7, 0, 0, 0, 10, 0, 0, 0, 150]], 1100);
  const x = shades.shown(1100)[0][0];
  assert.ok(x > first[0][0] && x <= 10 * (0.15 + GHOSTS.allow) + 1e-9, 'it goes on ahead and does not pass where it should be');
  // A new sample far off: it does not jump there, and it turns the short way.
  shades.take([[7, 20, 0, 0, 0, 0, 0, 350, 0]], 1116);
  const [[nx, , , nyaw]] = shades.shown(1132);
  assert.ok(nx > x && nx < 20, 'toward it, not onto it');
  assert.ok(nyaw > 350 || nyaw === 0, 'from 0 to 350 by way of 359');
  let at = 1132;
  for (let i = 0; i < 60; i++) { at += 16; shades.take([[7, 20, 0, 0, 0, 0, 0, 350, 0]], at); shades.shown(at); }
  const settled = shades.shown(at)[0];
  assert.ok(Math.abs(settled[0] - 20) < 0.01 && Math.abs(settled[3] - 350) < 0.1, 'and is there within the second');
  // Standing still in what it was last told, it holds, then is gone at two seconds.
  assert.equal(shades.shown(at + GHOSTS.gone - 1).length, 1);
  assert.equal(shades.shown(at + GHOSTS.gone).length, 0);
  // One who is not in the rows has left at once. Rows that are not rows are left out.
  shades.take([[1, 0, 0, 0, 0, 0, 0, 0, 0], [2, 0, 0, 0, 0, 0, 0, 0, 0], [3, 0, 0, '@ada', 0, 0, 0, 0, 0], [4, 0, 0, 0], 'x'], 9000);
  assert.equal(shades.shown(9000).length, 2);
  shades.take([[2, 0, 0, 0, 0, 0, 0, 0, 0]], 9010);
  assert.equal(shades.shown(9010).length, 1);
  shades.take([], 9020);
  assert.equal(shades.shown(9020).length, 0);
  shades.take('ghosts', 9030);
});

test('the page is served the module, and a ghost\'s shadow is a body\'s size', () => {
  assert.ok(browserModules.includes('ghosts'));
  assert.equal(GHOST_BODY.length, 1);
  assert.equal(GHOST_BODY[0].y - GHOST_BODY[0].h / 2, 0, 'it stands on its feet');
});

async function open(t, options) {
  const dir = await mkdtemp(join(tmpdir(), 'rax-ghosts-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [], ...options });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  t.after(() => app.close());
  const at = `http://127.0.0.1:${app.server.address().port}/ghosts`;
  const send = (value, secret, raw) => fetch(at, { method: 'POST', body: raw ?? JSON.stringify(value),
    headers: { 'content-type': 'application/json', ...(secret != null && { 'x-rax-ghosts': secret }) } });
  return { app, send };
}

test('/ghosts is not there with no secret set', async t => {
  const { app, send } = await open(t, { ghostsSecret: '' });
  assert.equal((await send(post(), 'anything')).status, 404);
  assert.equal((await send(post())).status, 404);
  assert.equal(app.ghosts.on, false);
});

test('/ghosts takes a post with the secret alone, and answers with bodies and no names', async t => {
  const { app, send } = await open(t, { ghostsSecret: 's3cret' });
  assert.equal((await send(post())).status, 401, 'no secret');
  assert.equal((await send(post(), 's3cre')).status, 401, 'the wrong one');
  assert.equal((await send(post(), 's3cret!')).status, 401);
  assert.equal((await send({ bodies: 'x' }, 's3cret')).status, 400, 'not a post');
  assert.equal((await send(null, 's3cret', '{"server":')).status, 400, 'not JSON');
  assert.equal((await send(post([[0, 1, 0, 2, 3, 0, -4, '@ada']]), 's3cret')).status, 400, 'a name where a number goes');
  assert.equal((await send(null, 's3cret', JSON.stringify(post([body()], { pad: 'x'.repeat(GHOSTS.post) })))).status, 400, 'more than a post of bodies can be');
  // No one is on the stage, so there is no bowl to be in: the answer is empty and nothing is kept.
  const r = await send(post(), 's3cret');
  assert.equal(r.status, 200);
  assert.equal(r.headers.get('cache-control'), 'no-store');
  const answer = await r.json();
  assert.deepEqual(Object.keys(answer).sort(), ['at', 'bodies']);
  assert.ok(Number.isFinite(answer.at) && Math.abs(answer.at - Date.now()) < 5000);
  assert.deepEqual(answer.bodies, []);
  assert.deepEqual(app.ghosts.rows(), [], 'with the stage not the open bowl, none are kept');
  assert.equal(app.rooms.has(STAGE), false);
});
