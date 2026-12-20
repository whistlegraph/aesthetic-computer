// The pool settles to the world's gravity as the bowl tilts under it.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { WALK } from '../bowl-walk.mjs';
import { BOWL_COURT, bowlHeight } from '../skate-bowl.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, SEA_PERIOD, POOL_LAG, voyage, seaLevel, bowlLevel, bowlSurface,
  drainSurface, poolSlope, poolLean, deckWaterLevel, waterSurface, boardWaterline, drainCurrent } from '../bowl-ship.mjs';
import { paintWash, BowlDye } from '../bowl-wash.mjs';
import { contactLevelAt } from '../water-motion.mjs';
import { poolLife } from '../pool-life.mjs';

const start = Date.UTC(2026,11,20)/1000, wave = start - voyage(start).wash.age;
const at = (age, cycle = 0) => voyage(wave + cycle*SEA_PERIOD + age);
const steep = slope => Math.hypot(slope[0],slope[1]);
const flat = [0,1,0], still = [0,0,0];
// A deck heeled so that +x is its low side.
const heel = k => { const l = Math.hypot(k,1); return [-k/l,1/l,0]; };

test('a bare age is the level pool it always was', () => {
  for (const age of [9.5, 11, FULL_AT, 25, DRAIN_AT, DRAIN_AT+3, DRAIN_AT+9, WASH_END-1, WASH_END, 80]) {
    for (const [x,z] of [[0,0],[3,0],[-6,4],[0,10],[9,-8],[12.5,0],[13.9,0],[15,0]]) {
      const r = Math.hypot(x,z), level = bowlLevel(age);
      const was = !level || r >= WALK.inner || r >= WALK.outer*Math.min(1,Math.max(0,(WASH_END-age)/8))**.78 ||
        drainSurface(age,r) <= bowlHeight(x,z,WALK.inner) ? -Infinity : drainSurface(age,r);
      assert.equal(bowlSurface(age,x,z), was);
      assert.equal(bowlSurface({age},x,z), was);
      assert.equal(bowlSurface({age,slope:[0,0]},x,z), was);
      assert.equal(boardWaterline(age,x,z), was-.08);
    }
    assert.equal(drainSurface(age,4), drainSurface(age,4,0));
  }
  assert.equal(bowlSurface(FULL_AT,3,4), 2.55);
  assert.equal(steep(poolSlope(flat,still,FULL_AT)), 0);
});

test('a steady tilt leaves the pool level with the sea', () => {
  const up = heel(.06), slope = poolSlope(up,still,20);
  assert.ok(Math.abs(slope[0]-.06) < 1e-12 && slope[1] === 0);
  const course = {up, heave:.3};
  // The sea's plane and the pool's differ by one height everywhere.
  const gap = (x,z) => bowlSurface({age:20,slope},x,z) - seaLevel(course,x,z);
  for (const [x,z] of [[5,0],[-8,3],[0,-9],[7,7]]) assert.ok(Math.abs(gap(x,z)-gap(0,0)) < 1e-12);
  // The low side is the deep one.
  assert.ok(bowlSurface({age:20,slope},8,0) > 2.55 && bowlSurface({age:20,slope},-8,0) < 2.55);
});

test('the voyage carries the slope, and the water trails the deck', () => {
  let now = 0, ago = 0, ahead = 0, n = 0;
  const level = c => [-c.up[0]/c.up[1], -c.up[2]/c.up[1]];
  const miss = (a,b) => (a[0]-b[0])**2 + (a[1]-b[1])**2;
  for (let cycle = 0; cycle < 3; cycle++) for (let age = FULL_AT+1; age < DRAIN_AT; age += .25) {
    const c = at(age,cycle), {slope} = c.wash;
    assert.deepEqual(slope, poolSlope(c.up,c.rates,age));
    assert.deepEqual(at(age,cycle).wash.slope, slope, 'a second observer reads the same water');
    const limit = (WALK.y-2.55)/WALK.inner;
    assert.ok(steep(slope) <= limit+1e-12);
    if (steep(slope) > limit-1e-9) continue;
    // Deck coordinates: the deck's low side is where world up leans away from.
    const low = [-c.up[0]+POOL_LAG*c.rates[0], -c.up[2]+POOL_LAG*c.rates[2]], l = Math.hypot(...low);
    assert.ok(bowlSurface(c.wash,8*low[0]/l,8*low[1]/l) >= bowlSurface(c.wash,-8*low[0]/l,-8*low[1]/l));
    now += miss(slope,level(c));
    ago += miss(slope,level(voyage(wave+cycle*SEA_PERIOD+age-POOL_LAG)));
    ahead += miss(slope,level(voyage(wave+cycle*SEA_PERIOD+age+POOL_LAG)));
    n++;
  }
  assert.ok(n > 200);
  // It is where level was a moment ago: nearer that than now, and far from what comes next.
  assert.ok(ago < now/9 && now < ahead/2, `${ago/n} ${now/n} ${ahead/n}`);
  assert.ok(Math.sqrt(ago/n) < .012);
  assert.ok(Math.sqrt(now/n) > .02, 'the deck really moves under the pool');
});

test('the bowl holds the same water at any tilt', () => {
  const mean = (wash, radius, hole) => {
    let sum = 0, n = 0;
    for (let i = -44; i <= 44; i++) for (let j = -44; j <= 44; j++) {
      const x = i/4, z = j/4, r = Math.hypot(x,z);
      if (r > radius || r < hole) continue;
      const y = bowlSurface(wash,x,z);
      assert.ok(Number.isFinite(y), 'the court stays covered');
      sum += y; n++;
    }
    return sum/n;
  };
  for (const age of [10.5, 20, DRAIN_AT+4, DRAIN_AT+8]) {
    // The open mat is dry. Count the pool standing around it.
    const hole = age > DRAIN_AT ? 6 : 0;
    // The steepest lean the pool allows at this depth, on two bearings.
    for (const up of [heel(.4), [.2,.9,-.3]]) {
      const slope = poolSlope(up,[.1,0,-.2],age);
      assert.ok(steep(slope) > .01);
      for (const radius of [BOWL_COURT, 8])
        assert.ok(Math.abs(mean({age,slope},radius,hole) - mean(age,radius,hole)) < 1e-9);
    }
  }
});

test('the pool never stands above the lip or bares the court', () => {
  for (let age = 9; age <= WASH_END; age += .5) {
    const slope = poolSlope(heel(.5),[.3,0,.3],age), level = bowlLevel(age);
    if (!level) { assert.deepEqual(slope,[0,0]); continue; }
    assert.ok(level + steep(slope)*WALK.inner <= WALK.y + 1e-9);
    assert.ok(drainSurface(age,BOWL_COURT,-steep(slope)*BOWL_COURT) >= -1e-9);
  }
  assert.deepEqual(at(WASH_END+20).wash.slope, [0,0]);
  // Past the lip there is no pool to lean.
  assert.equal(bowlSurface({age:20,slope:[.11,0]},14,0), -Infinity);
  // The open mat stays dry however the bowl heels.
  assert.equal(bowlSurface({age:DRAIN_AT+3,slope:[.1,0]},2,0), -Infinity);
});

test('the low bank floods higher and the high bank dries', () => {
  const wash = {age:20, slope:[.09,0]};
  const shore = dir => {
    for (let r = BOWL_COURT; r < WALK.inner; r += .002) if (!Number.isFinite(bowlSurface(wash,dir*r,0))) return r;
    return WALK.inner;
  };
  const level = (() => { for (let r = BOWL_COURT; r < WALK.inner; r += .002) if (!Number.isFinite(bowlSurface(20,r,0))) return r; })();
  assert.ok(shore(1) > level + .3 && shore(-1) < level - .3, `${shore(-1)} ${level} ${shore(1)}`);
  assert.ok(Math.abs(bowlHeight(shore(1),0,WALK.inner) - (2.55+.09*shore(1))) < .05);
});

test('swimmers, boards, the camera, the dye and the animals read one surface', () => {
  let leaning = 0, riding = 0;
  for (const age of [10.5, 12.5, 14, 25, DRAIN_AT+5, DRAIN_AT+11]) {
    const c = at(age,1), {wash} = c;
    if (steep(wash.slope) > .02) leaning++;
    for (const [x,z] of [[0,5],[7,-3],[-9,2],[11.5,0],[-12.5,3],[4,12]]) {
      const y = bowlSurface(wash,x,z);
      assert.equal(boardWaterline(wash,x,z), y-.08);
      if (age >= 13) {
        assert.equal(deckWaterLevel(c,x,z), y);
        assert.equal(contactLevelAt(c,'stage',{x,y:1,z}), y);
        if (Number.isFinite(y)) assert.equal(waterSurface(c,x,z,1), y);
      }
      assert.equal(drainCurrent(wash,x,z) === null, !(age > DRAIN_AT && Number.isFinite(y)));
      const want = Number.isFinite(y)
        ? drainSurface(age,Math.hypot(x,z),poolLean(wash,x,z)) : -Infinity;
      assert.equal(y, want);
      if (!Number.isFinite(y)) assert.equal(new BowlDye().pigment(wash,x,1,z), 0);
    }
    // Each animal keeps its place and rides up or down with the water over it.
    const level = poolLife({...wash,slope:undefined});
    poolLife(wash).forEach((animal,i) => {
      const top = bowlSurface(wash,animal.x,animal.z), lean = poolLean(wash,animal.x,animal.z);
      assert.ok(animal.x === level[i].x && animal.z === level[i].z);
      if (!Number.isFinite(top)) return;
      assert.ok(animal.y > top-.8 && animal.y < top+4, // (a minnow leaps in over a pool that is still filling, and the lean may stand the water low under it)
        `${animal.kind} is at the surface`);
      if (age < DRAIN_AT && Math.abs(animal.y-level[i].y-lean) < 1e-9 && Math.abs(lean) > .05) riding++;
    });
  }
  assert.ok(leaning >= 4 && riding > 3, `${leaning} ${riding}`);
  // The filling pool joins the standing one without a step.
  const before = at(12.999,1), after = at(13,1);
  for (const [x,z] of [[8,0],[-8,0],[0,8],[0,-8]])
    assert.ok(Math.abs(deckWaterLevel(before,x,z)-deckWaterLevel(after,x,z)) < .01);
});

test('the drawn surface is the surface the players swim in', () => {
  for (const age of [14, 25, DRAIN_AT+6]) {
    const c = at(age,2), {wash} = c, points = [];
    assert.ok(steep(wash.slope) > .01);
    paintWash({quad:(...p) => points.push(...p.slice(0,4)), tri() {}},c);
    let checked = 0, deep = -Infinity, shallow = Infinity;
    for (const p of points) {
      const [x,y,z] = p, r = Math.hypot(x,z);
      if (r < 5 || r > BOWL_COURT) continue;
      // Ripples move a vertex by a couple of centimetres.
      const off = y - drainSurface(age,r,poolLean(wash,x,z));
      assert.ok(Math.abs(off) < .03, `${age} ${x} ${z} ${off}`);
      const lean = poolLean(wash,x,z);
      if (lean > deep) deep = lean;
      if (lean < shallow) shallow = lean;
      checked++;
    }
    assert.ok(checked > 500 && deep > .05 && shallow < -.05);
    // No spoke carries the water over the lip.
    for (const [x,y,z] of points) if (Math.hypot(x,z) <= WALK.inner) assert.ok(y <= WALK.y + .03);
  }
});
