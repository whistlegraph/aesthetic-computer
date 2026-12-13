import assert from 'node:assert/strict';
import test from 'node:test';
import { ReleaseFollower } from '../release-follow.mjs';

const storage = () => {
  const records = new Map();
  return { getItem: k => records.get(k) ?? null, setItem: (k, v) => records.set(k, v), removeItem: k => records.delete(k) };
};

test('only a changed loaded page rings on arrival, once per pane, even with a stale cache', () => {
  const tab = storage(), at = () => 1700000000000;
  const a = new ReleaseFollower('a', tab, at);
  assert.equal(a.updated, false);
  for (const observed of [null, 'a', 'a']) a.observe(observed);
  assert.equal(a.target, null);
  a.observe('b');
  assert.equal(a.take(), true);
  assert.equal(a.take(), false);
  const stale = new ReleaseFollower('a', tab, at);
  assert.equal(stale.updated, false);
  stale.observe('b');
  assert.equal(stale.target, null);
  const fresh = new ReleaseFollower('b', tab, at);
  assert.equal(fresh.updated, true);
  assert.equal(new ReleaseFollower('b', tab, at).updated, false);
});

test('reload waits for a quiet reset or ten quiet seconds; active play and rollbacks cancel it', () => {
  let now = 100000;
  const r = new ReleaseFollower('a', storage(), () => now);
  r.observe('b');
  const quiet = { active: false, reset: 0 };
  assert.equal(r.canReload(quiet, false), false);
  now += 9999;
  assert.equal(r.canReload(quiet, false), false);
  assert.equal(r.canReload({ active: true, reset: now }, false), false);
  now += 100;
  const reset = { active: false, reset: now };
  assert.equal(r.canReload(reset, true), false);
  assert.equal(r.canReload(reset, false), true);
  r.observe('a');
  assert.equal(r.take(), false);
  r.observe('c');
  assert.equal(r.canReload(quiet, false), false);
  now += 10001;
  assert.equal(r.canReload(quiet, false), true);
});

test('unequal packet delays and monotonic clock origins produce the same UTC audio deadline', async () => {
  const { WorldCues } = await import('../release-follow.mjs');
  const { Connection } = await import('../connection.mjs');
  const epoch = 1800000000000;
  const message = { startAt: epoch - 4000, updateAt: epoch + 1000, stopAt: epoch + 4700 };
  for (const [origin, trip] of [[10000, 16], [120000, 180]]) {
    const clock = new Connection(), cues = new WorldCues();
    const sent = clock.probe(origin);
    clock.reply(sent.at, origin + trip, epoch + trip / 2);
    cues.observe(message);
    cues.observe({ ...message, stopAt: 0 });
    const played = [];
    for (const elapsed of [trip, trip + 5, 4140, 4700, 9000]) {
      const now = origin + elapsed + clock.utcOffset;
      cues.schedule(now, (_, delay) => played.push(now + delay * 1000));
    }
    assert.deepEqual(played, [message.updateAt, message.stopAt]);
    const late = new WorldCues();
    late.observe(message);
    late.schedule(epoch + 10000, () => assert.fail('expired cue replayed'));
  }
});
