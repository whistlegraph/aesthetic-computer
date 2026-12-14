import test from 'node:test';
import assert from 'node:assert/strict';
import { mimeStar, mimeStars, loadMimeSky } from '../mime-sky.mjs';

const post = { code: 'painting_6b1d79da0f1d7b445d8c36eb', board: 'image/png', when: '2026-12-12T16:44:10.112Z', replies: 0, color: { r: 255, g: 0, b: 128 }, short: 'mp6' };

test('a MIME is the same star for everyone: its place comes from its key alone', () => {
  const a = mimeStar(post), b = mimeStar({ ...post, replies: 9, when: '2020-01-01' });
  assert.deepEqual([a.x, a.y, a.z, a.distance], [b.x, b.y, b.z, b.distance]);
  assert.ok(Math.abs(Math.hypot(a.x, a.y, a.z) - 1) < 1e-9);
  assert.ok(a.y > 0.07, 'over the horizon');
  assert.ok(a.distance >= 1200 && a.distance <= 2400);
  assert.equal(a.color, 0xff0080, 'the author\'s colour');
  assert.notDeepEqual([a.x, a.z], [mimeStar({ ...post, code: 'tape_1' }).x, mimeStar({ ...post, code: 'tape_1' }).z]);
});

test('fresh or talked-about MIMEs burn bigger; an authorless one wears its format', () => {
  const now = Date.parse('2026-12-13');
  const fresh = mimeStar(post, now), old = mimeStar({ ...post, when: '2025-01-01' }, now);
  assert.ok(fresh.size > old.size && fresh.bright && !old.bright);
  assert.equal(mimeStar({ ...post, color: null, board: 'text/x-lisp' }).color, 0xd4ffcc);
  assert.equal(mimeStars([post, null, {}]).length, 1);
});

test('the catalogue is asked once, and a failure leaves the old stars', async () => {
  let calls = 0;
  const sky = await loadMimeSky({ fetch: async () => { calls++; throw new Error('offline'); }, origin: 'rax.ac' });
  assert.equal(sky, null);
  await loadMimeSky({ fetch: async () => { calls++; } });
  assert.equal(calls, 1);
});
