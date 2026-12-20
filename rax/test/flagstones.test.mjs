import test from 'node:test';
import assert from 'node:assert/strict';
import { flagstones, flagstoneGround } from '../flagstones.mjs';
import { bowlHeight, BOWL_COURT, BOWL_LIP } from '../skate-bowl.mjs';
import { STAGE_HALF } from '../world.mjs';
import { BANK_INSETS } from '../bowl-walk.mjs';
import { SERVE } from '../bowl-soccer.mjs';
import { stoneCover, stoneSocket } from '../soccer-panels.mjs';
import { OBBY_BUTTON, Obby } from '../obby.mjs';
import { obbySocket, obbyStones } from '../obby-stones.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON } from '../bank-stone.mjs';
import { plantFlower } from '../freaky-flower.mjs';
import { flowerSocket, flowerStone, headsSocket, headsStone, rocketSocket, rocketStone } from '../stone-plug.mjs';
import { RACK, ROCKET_BUTTON } from '../raxette.mjs';
import { saberRack, saberSocket } from '../saber-model.mjs';
import { model } from '../paint.mjs';

test('the six game stones fit their grout without moving the two touch screens', () => {
  const stones = [SERVE,OBBY_BUTTON,FLOWER_BUTTON,RACK,HEADS_BUTTON,ROCKET_BUTTON], edges = [];
  const screens = (socket, bowlPaint = true) => {
    const triangles = [];
    flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF), {
      court:BOWL_COURT, socket, bankInset:BANK_INSETS, bowlPaint,
      bankFace(a,b,c,panel) { if (panel) triangles.push([a,b,c]); },
    });
    return triangles;
  };
  const withGames = screens(stones.map((stone,i)=>({...stone,capture:(_,edge)=>{ edges[i]=edge; }})));
  assert.ok(withGames.length);
  assert.deepEqual(withGames,screens([]));
  assert.deepEqual(withGames,screens([], false));
  assert.deepEqual(edges,stones.map(stone=>stone.edge));
});

test('the folded lip has no open edges, including the radio inset and the mirror view', () => {
  const key = point => point.map(v=>Math.round(v*1e6)).join(',');
  for (const bevel of [true,false]) {
    const mesh = flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF), {
      court:BOWL_COURT, bankInset:BANK_INSETS, bowlPaint:true, bevel,
    });
    // Every edge touching the cut must have a matching neighbour. Include
    // height in the key so a mismatch in either bevel also fails the test.
    const count = new Map();
    for (const face of mesh) for (let i=0; i<3; i++) {
      const a = face[i], b = face[(i+1)%3];
      if ([a,b].every(([x,,z])=>Math.abs(Math.hypot(x,z)-BOWL_LIP)>1e-7)) continue;
      const edge = [key(a),key(b)].sort().join(' ');
      count.set(edge,(count.get(edge)||0)+1);
    }
    assert.ok(count.size > 100);
    for (const [edge,uses] of count) assert.equal(uses,2,edge);
  }
});

test('game stones have neutral seams and stay behind the skating surface', () => {
  function embedded(mesh,dx=0,dy=0,dz=0) {
    assert.ok(mesh.length);
    for (let i=0;i<mesh.length;i+=6) {
      const x=mesh[i]+dx, y=mesh[i+1]+dy, z=mesh[i+2]+dz;
      assert.ok(Math.hypot(x,z)>STAGE_HALF || y<=bowlHeight(x,z,STAGE_HALF)+1e-5,
        'a game stone protrudes through the bank');
    }
  }
  for (const socket of [stoneSocket,obbySocket,flowerSocket,saberSocket,headsSocket,rocketSocket]) {
    const mesh=model(socket);
    embedded(mesh);
    for (let i=3; i<mesh.length; i+=6) {
      assert.equal(mesh[i],mesh[i+1]);
      assert.equal(mesh[i],mesh[i+2]);
    }
  }
  saberRack()(embedded);
  headsStone()(embedded,true,true,false);
  const rocket=rocketStone();
  rocket(embedded);
  rocket(embedded,{kind:'rocket'});
  for (const open of [0,.12,.25,.5,.75,1]) rocket.slide(embedded,open);
  const cover=stoneCover(), flower=flowerStone(), climb=obbyStones();
  cover(embedded);
  for (const serve of [0,.12,.25,.5,.75,1]) cover(embedded,{serve},{still:true});
  flower(embedded);
  flower(embedded,plantFlower(0),1);
  climb(embedded);
  // The first mesh is the wall switch. Only the platforms should rise.
  let switchDrawn=false;
  climb((...args)=>{
    if (!switchDrawn) embedded(...args);
    switchDrawn=true;
  },new Obby(0).snapshot([]),20,true);
  assert.ok(switchDrawn);
});

test('the rocket mark lights in reach and while reserved, but stays hidden during another game', () => {
  const draw = rocketStone();
  function panel(duel,enabled=true,near=false) {
    let mesh;
    draw(m=>{ mesh=m; },duel,enabled,near);
    return mesh;
  }
  const idle=panel(), near=panel(null,true,true), blank=panel(null,false,true);
  assert.ok(blank.length<idle.length);
  assert.equal(near.length,idle.length);
  let color=false;
  for (let i=3;i<idle.length;i+=6) {
    if (i<blank.length) assert.ok(idle[i+1]>idle[i]);
    if (idle[i]===idle[i+1] && near[i]!==near[i+1]) color=true;
  }
  assert.ok(color);
  assert.equal(panel({kind:'rocket'}),near);
  assert.equal(panel({kind:'rocket',result:{winner:1}}),idle);
  const slides=[];
  for (const open of [0,.25,.75,1]) draw.slide((mesh,x,y,z)=>{
    assert.equal(mesh,near);
    slides.push(Math.hypot(x,y,z));
  },open);
  assert.equal(slides.length,3,'the open door leaves no visible lid');
  assert.ok(slides[0]===0 && slides[1]>0 && slides[2]>slides[1]);
});

test('stone texture bands decode into reusable corner coordinates without rounding', () => {
  const out = new Float64Array(6);
  for (let band = -1; band <= 16; band++) {
    const u = 64 * band + .17, v = -1.076;
    const a = band * Math.PI / 8, x = (u - 64 * band) * 1.7, z = v * 1.7;
    const expected = [Math.cos(a) * x + Math.sin(a) * z, -Math.sin(a) * x + Math.cos(a) * z];
    assert.equal(flagstoneGround(u, v, out, 2), out);
    assert.deepEqual([...out], [0, 0, ...expected, 0, 0]);
  }
});

test('one stone can be inked black without moving its joints or recoloring a neighbour', () => {
  const original = flagstones(4, () => 0);
  const altered = flagstones(4, () => 0, { colorAt: (i, k) => i === 0 && k === 0 ? 0 : undefined });
  let changed = 0;
  assert.equal(altered.length, original.length);
  for (const [i, triangle] of altered.entries()) {
    assert.deepEqual(triangle.slice(0, 3), original[i].slice(0, 3));
    if (triangle[3].every(ink => ink === 0)) changed++;
    else assert.deepEqual(triangle[3], original[i][3]);
    for (let j = 0; j < 3; j++) {
      const [x,z] = flagstoneGround(...triangle[4][j]);
      assert.ok(Math.hypot(x-triangle[j][0],z-triangle[j][2]) < 1e-10);
    }
  }
  assert.ok(changed > 0 && changed < altered.length);
});
