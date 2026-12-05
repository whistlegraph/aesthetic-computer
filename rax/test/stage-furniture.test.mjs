import test from 'node:test';
import { reconcile } from '../net.mjs';
import assert from 'node:assert/strict';
import { STAGE, halfOf, roofBoxes, droneSolidHit, move, spawn, eyeHeightOf, TOWER_DIAL, STAGE_SPEAKER, rayBox } from '../world.mjs';
import { STAGE_RADIO, STAGE_RACK, STAGE_FLAG, BALLOON_NOZZLE, NADE_TABLE, wavePlatforms, wavePlatformTop, WAVE_PLATFORM_TICKS } from '../stage-furniture.mjs';

import { panelHit, PANEL_REACH } from '../panel.mjs';

const boxes = roofBoxes(halfOf(STAGE), STAGE);
const acrossX = (at, y, solids = boxes) => droneSolidHit(
  { x: at.x - 2, y, z: at.z }, { x: at.x + 2, y, z: at.z }, solids);
const acrossZ = (x, y, z, solids = boxes) => droneSolidHit({ x, y, z: z - 2 }, { x, y, z: z + 2 }, solids);

test('stage-only fittings meet a drone at the mast, rack, cabinet, dispenser and grenade stand', () => {
  const rack = acrossZ(0, STAGE_RACK.height - 0.08, STAGE_RACK.z);
  assert(rack && rack.z < STAGE_RACK.z, 'the rack stops a rotor at its front edge');
  for (const [at, y] of [[STAGE_RADIO, STAGE_RADIO.faceY], [STAGE_FLAG, 2.8], [BALLOON_NOZZLE, 0.55]])
    assert(acrossX(at, y)?.x < at.x);
  assert(acrossZ(NADE_TABLE.x, NADE_TABLE.height - 0.06, NADE_TABLE.z)?.z < NADE_TABLE.z);
  for (const room of ['lobby', 'studio', 'roof']) {
    const other = roofBoxes(halfOf(STAGE), room);
    assert(!other.some(box => box.fixture));
    assert.equal(acrossX(STAGE_RADIO, STAGE_RADIO.faceY, other), null);
    assert.equal(acrossZ(0, STAGE_RACK.height - 0.08, STAGE_RACK.z, other), null);
  }
});

test('a drone fits below the rack and between the radio-table legs; its top and legs remain solid', () => {
  assert.equal(acrossZ(0, 0.35, STAGE_RACK.z), null);
  assert.equal(acrossX(STAGE_RADIO, 0.35), null);
  assert(acrossX(STAGE_RADIO, STAGE_RADIO.faceY - .35), 'radio tabletop');
  assert(acrossX({ x: STAGE_RADIO.x, z: STAGE_RADIO.z + 0.81 }, 0.35), 'radio leg rotated into world coordinates');
});

test('a standing player looking level reaches the centre of the radio glass before the cabinet', () => {
  const at = {x:TOWER_DIAL.x-1.5, y:eyeHeightOf(spawn(0)), z:TOWER_DIAL.z};
  const forward = {x:1, y:0, z:0};
  const hit = panelHit(TOWER_DIAL, at, forward, PANEL_REACH);
  assert.deepEqual(hit, {t:1.5, x:TOWER_DIAL.cols/2, y:TOWER_DIAL.rows/2});
  const cabinet = boxes.filter(b => b.fixture === 'radio');
  const casing = Math.min(...cabinet.map(b => rayBox(at, forward, b, PANEL_REACH)));
  assert(casing > hit.t && casing < hit.t + .04);
  assert.equal(STAGE_SPEAKER.y, TOWER_DIAL.y);
});

test('combat clears all five practice fittings and reuses the same roof and switch on return', () => {
  const half = halfOf(STAGE), combat = roofBoxes(half, STAGE, false);
  assert.deepEqual(new Set(combat.filter(b => b.fixture).map(b => b.fixture)), new Set(['schemeSwitch']));
  assert.deepEqual(combat.filter(b => !b.fixture && !b.wavePlatform), boxes.filter(b => !b.fixture));
  for (const [at, y] of [[STAGE_RADIO,STAGE_RADIO.faceY], [STAGE_FLAG,2.8], [BALLOON_NOZZLE,.55]]) {
    assert.equal(acrossX(at,y,combat),null);
    assert(acrossX(at,y,roofBoxes(half,STAGE,true)));
  }
  assert.equal(acrossZ(0, .84, STAGE_RACK.z, combat), null);
  assert.equal(acrossZ(NADE_TABLE.x, .79, NADE_TABLE.z, combat), null);
  assert.strictEqual(roofBoxes(half,STAGE,true),boxes);
});

test('all gun slots stay on the raised deck and each moving landing carries a standing body through every wave', () => {
  const half = halfOf(STAGE), idle = {yaw:0, pitch:0, right:0, fwd:0, buttons:0};
  for (let wave=1; wave<=7; wave++) {
    const old=wavePlatforms(wave,0), end=wavePlatforms(wave);
    if (wave>1) assert.notEqual(old[2].xMax,end[2].xMax);
    assert.equal(old[0].yMax,wavePlatformTop(wave-1));
    for(let slot=0;slot<32;slot++) {
      const angle=slot*Math.PI*(3-Math.sqrt(5)), radius=1.6*Math.sqrt(slot);
      assert(Math.abs(Math.cos(angle)*radius)+.55 < end[0].xMax);
      assert(Math.abs(Math.sin(angle)*radius)+.55 < end[0].zMax);
    }
    const people=old.map(b=>{
      const p=spawn(0);
      return {...p, x:(b.xMin+b.xMax)/2, z:(b.zMin+b.zMax)/2, y:b.yMax+eyeHeightOf(p), onGround:true};
    });
    for(let t=0;t<=WAVE_PLATFORM_TICKS;t++) {
      const decks = wavePlatforms(wave,t), walls=roofBoxes(half, STAGE, false, wave,t);
      decks.forEach((b,i)=>{
        assert(walls.includes(b));
        const p=people[i]=move(people[i],idle,[],0,walls);
        assert(p.onGround && Math.abs(p.y-eyeHeightOf(p)-b.yMax)<.00001, 'wave '+wave+' deck '+i+' tick '+t);
      });
    }
  }
  assert(!boxes.some(b=>b.wavePlatform));
});

test('replaying pending input samples the same moving deck on each server tick', () => {
  const half = halfOf(STAGE), wave = 3, tick = 3000, eye = spawn(0);
  const fixedAt = t => roofBoxes(half,STAGE,false,wave,t-tick);
  const authority = {...eye,x:0,z:0,y:wavePlatformTop(wave,0)+eyeHeightOf(eye),onGround:true};
  const pending = Array.from({length:28},(_,i)=>({seq:i+1,yaw:0,pitch:0,right:0,fwd:0,buttons:0}));
  let expected = authority;
  for (const c of pending) expected = move(expected,c,[],(tick+c.seq)/60,fixedAt(tick+c.seq));
  const actual = reconcile(authority,pending,0,[],tick,fixedAt);
  assert.deepEqual(actual.player,expected);
  assert(Math.abs(actual.player.y-eyeHeightOf(actual.player)-wavePlatformTop(wave,pending.length))<1e-6);
});
