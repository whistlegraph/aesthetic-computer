import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { STAGE, MAX_PLAYERS, CFG } from '../world.mjs';
import { rackFor } from '../armory.mjs';
import { HATCHES, HATCH_HOMES, hatchPoint, approachHatch, spinHeads } from '../heads-round.mjs';
import { HEADS_BUTTON } from '../bank-stone.mjs';

test('the Flying Heads stone alone supplies a full multiplayer round', () => {
  const m = new Match({random:()=>.55});
  m.headsRound = spinHeads(0,()=>.55);
  const rack = rackFor(STAGE,HATCHES.map((_,i)=>i),HATCH_HOMES);
  assert.equal(HATCHES[0],HEADS_BUTTON);
  const home = HATCH_HOMES[0];
  for (const gun of rack) {
    assert.equal(gun.stageSlot,0);
    assert.deepEqual([gun.x,gun.shelf,gun.z],[home.x,home.y,home.z]);
  }
  m.setObjects(rack);
  const loans = new Set();
  for (let seat=0; seat<=MAX_PLAYERS; seat++) {
    const ready = [...m.items.values()].filter(gun=>gun.onHatch);
    assert.equal(ready.length,1);
    const gun = ready[0];
    assert.equal(gun.stageSlot,0);
    const start = hatchPoint(0,0);
    assert.deepEqual([gun.x,gun.y,gun.z],[start.x,start.y,start.z]);
    assert.ok(!loans.has(gun.id));
    if (seat===MAX_PLAYERS) break;
    loans.add(gun.id);
    gun.holder=seat;
    gun.onHatch=false;
    m.deal(gun);
    assert.equal(gun.holder,seat);
  }
  assert.equal(loans.size,MAX_PLAYERS);
});

test('every teammate starts facing the same opening with space to stand', () => {
  const home=HATCH_HOMES[0], positions=[];
  for (let seat=0;seat<MAX_PLAYERS;seat++) {
    const p=approachHatch(seat);
    const dx=home.x-p.x, dz=home.z-p.z;
    assert.ok(Math.hypot(dx,dz)<3.1);
    assert.ok(Math.abs(p.yaw-Math.atan2(dx,dz)*180/Math.PI)<1e-8);
    for (const other of positions) assert.ok(Math.hypot(p.x-other.x,p.z-other.z)>=2*CFG.playerRadius);
    positions.push(p);
  }
});
