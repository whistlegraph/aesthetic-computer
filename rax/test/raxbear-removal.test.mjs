import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { STAGE_HALF, ICE_BOWL, HOLIDAY_BOWL, slabOf } from '../world.mjs';

test('Raxbear stays absent across bowl changes and a pending respawn', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }]);
  m.join();
  m.join();
  for (const mode of [null, HOLIDAY_BOWL, ICE_BOWL, null]) {
    m.setFocusedBowl(mode);
    m.catBack = m.tick + 2;
    for (let i = 0; i < 10; i++) {
      m.step();
      assert.ok(m.cat == null);
      assert.equal(m.snapshot().cat, undefined);
      assert.equal(m.events.some(e => ['cat', 'pet', 'catback', 'catgib'].includes(e.type)), false);
    }
  }
});
