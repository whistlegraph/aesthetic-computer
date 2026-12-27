import test from 'node:test';
import assert from 'node:assert/strict';
import { walkSummary } from '../walk-summary.mjs';

test('the walk log folds by week into walkers, company and the guest funnel', () => {
  const until = Date.UTC(2026, 11, 27, 4), since = until - 14 * 86400000;
  const min = 60000, hour = until - 3600000;
  const visit = (who, from, to, more = {}) => ({ who, guest: !who.startsWith('@'), seated: true, room: 'origin',
    start: hour + from * min, distance: 150, spans: [[hour + from * min, hour + to * min]], ...more });
  const s = walkSummary([
    visit('@ann', 0, 12, { start: hour - 10 * 86400000, spans: [[hour - 10 * 86400000, hour - 10 * 86400000 + 12 * min]] }),
    visit('@jeffrey', 0, 10, { distance: 500 }),
    visit('@Ann', 2, 6),
    visit('@bob', 4, 8),
    visit('@cy', 4, 8, { room: 'jungle' }),
    visit('@still', 0, 9, { distance: 0, spans: [] }),
    visit('nufa', 20, 21, { country: 'US', referrerHost: null }),
    visit('mute', 20, 21, { seated: false, distance: 0, spans: [] }),
    visit('wall', 0, 50, { surface: 'ff1', distance: 0 }),
    { who: null, guest: false, seated: false, room: 'origin', start: hour, distance: 0 },
  ], { since, until, house: ['Jeffrey'] });

  assert.equal(s.weeks.length, 2);
  const [now, before] = s.weeks;
  assert.deepEqual(now.handles, { came: 4, walking: 3, minutes: 12 });
  assert.deepEqual(now.guests, { profiles: 2, seen: 1, seated: 1, moved: 1, walking: 1, minutes: 1 });
  assert.equal(now.screens, 1);
  assert.deepEqual(now.house, { minutes: 10 });
  // Ann and Bob overlap for two minutes; Cy is in another room. Jeffrey is company for neither count.
  assert.deepEqual(now.together, { minutes: 2, withHouse: 6 });
  assert.deepEqual(before.handles, { came: 1, walking: 1, minutes: 12 });
  assert.deepEqual(before.together, { minutes: 0, withHouse: 0 });

  assert.equal(s.walkers.handles, 3);
  assert.equal(s.walkers.guests, 1);
  assert.equal(s.walkers.handlesOnTwoDays, 1);
  assert.deepEqual(s.walkers.top[0], { who: '@ann', minutes: 16, days: 2 });
  assert.equal(s.walkers.topFiveShare, 1);
  // Only Ann is old enough to have had the chance to come back.
  assert.deepEqual(s.firstDay, [
    { minutes: 'under 10', walkers: 0, cameBack: 0 },
    { minutes: '10 to 30', walkers: 1, cameBack: 1 },
    { minutes: '30 or more', walkers: 0, cameBack: 0 },
  ]);
});

test('an empty log folds to empty weeks', () => {
  const until = Date.UTC(2026, 11, 27), s = walkSummary([], { since: until - 86400000, until });
  assert.equal(s.weeks.length, 1);
  assert.equal(s.weeks[0].house, undefined);
  assert.deepEqual(s.walkers.top, []);
  assert.equal(s.walkers.medianHandleMinutes, null);
});
