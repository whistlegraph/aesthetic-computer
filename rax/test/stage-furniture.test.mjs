import test from 'node:test';
import assert from 'node:assert/strict';
import { STAGE, halfOf, roofBoxes, droneSolidHit } from '../world.mjs';
import { STAGE_RADIO, STAGE_RACK, STAGE_FLAG, BALLOON_NOZZLE, NADE_TABLE } from '../stage-furniture.mjs';

const boxes = roofBoxes(halfOf(STAGE), STAGE);
const acrossX = (at, y, solids = boxes) => droneSolidHit(
  { x: at.x - 2, y, z: at.z }, { x: at.x + 2, y, z: at.z }, solids);
const acrossZ = (x, y, z, solids = boxes) => droneSolidHit({ x, y, z: z - 2 }, { x, y, z: z + 2 }, solids);

test('stage-only fittings meet a drone at the mast, rack, cabinet, dispenser and grenade stand', () => {
  const rack = acrossZ(0, STAGE_RACK.height - 0.08, STAGE_RACK.z);
  assert(rack && rack.z < STAGE_RACK.z, 'the rack stops a rotor at its front edge');
  for (const [at, y] of [[STAGE_RADIO, 1.14], [STAGE_FLAG, 2.8], [BALLOON_NOZZLE, 0.55]])
    assert(acrossX(at, y)?.x < at.x);
  assert(acrossZ(NADE_TABLE.x, NADE_TABLE.height - 0.06, NADE_TABLE.z)?.z < NADE_TABLE.z);
  for (const room of ['lobby', 'studio', 'roof']) {
    const other = roofBoxes(halfOf(STAGE), room);
    assert(!other.some(box => box.fixture));
    assert.equal(acrossX(STAGE_RADIO, 1.14, other), null);
    assert.equal(acrossZ(0, STAGE_RACK.height - 0.08, STAGE_RACK.z, other), null);
  }
});

test('a drone fits below the rack and between the radio-table legs; its top and legs remain solid', () => {
  assert.equal(acrossZ(0, 0.35, STAGE_RACK.z), null);
  assert.equal(acrossX(STAGE_RADIO, 0.35), null);
  assert(acrossX(STAGE_RADIO, 0.79), 'radio tabletop');
  assert(acrossX({ x: STAGE_RADIO.x, z: STAGE_RADIO.z + 0.81 }, 0.35), 'radio leg rotated into world coordinates');
});
