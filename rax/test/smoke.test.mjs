import test from 'node:test';
import assert from 'node:assert/strict';
import { SMOKE, puff, step, density, gone, level, cover, screenAt, through } from '../smoke.mjs';

const run = (p, seconds, air, dt = 1 / 60) => { for (let t = 0; t < seconds; t += dt) step(p, dt, air); return p; };

test('a hot puff rises, then stops rising as it cools', () => {
  const p = run(puff({ x: 0, y: 10, z: 0 }), 2);
  assert.ok(p.y > 13, `it has risen: ${p.y.toFixed(1)}`);
  const at = p.y; run(p, 8);
  const late = p.y; run(p, 2);
  assert.ok(late > at, 'still rising a while');
  assert.ok(p.y - late < 0.2, `and hangs when the heat is gone: ${(p.y - late).toFixed(2)} m in 2 s`);
});

test('it is carried off by the wind, and comes to the wind\'s speed', () => {
  const air = { x: 3, y: 0, z: 0 }, p = run(puff({ x: 0, y: 10, z: 0, heat: 0 }), 6, air);
  assert.ok(p.x > 10, `downwind: ${p.x.toFixed(1)} m`);
  assert.ok(Math.abs(p.vx - 3) < 0.1, `at the wind's speed: ${p.vx.toFixed(2)}`);
});

test('it grows, faster when blown about, and thins by the cube', () => {
  const still = run(puff({ x: 0, y: 10, z: 0, heat: 0, life: 99 }), 3), blown = run(puff({ x: 0, y: 10, z: 0, heat: 0, vx: 8, life: 99 }), 3);
  assert.ok(still.size > 1.3 && blown.size > still.size, `${still.size.toFixed(2)} then ${blown.size.toFixed(2)}`);
  assert.ok(Math.abs(density(still) - (1 / still.size) ** 3) < 1e-9);
});

test('one that mixes readily thins sooner than one that does not', () => {
  const slow = run(puff({ x: 0, y: 10, z: 0, heat: 0, life: 99, rate: 0.6 }), 4), fast = run(puff({ x: 0, y: 10, z: 0, heat: 0, life: 99, rate: 1.6 }), 4);
  assert.ok(density(fast) < density(slow) * 0.6);
});

test('it does not go through the floor: it rests and spreads', () => {
  const p = run(puff({ x: 0, y: 1, z: 0, vy: -6, heat: 0, floor: 0 }), 2);
  assert.ok(p.y >= p.size * 0.3 - 1e-9 && p.vy >= 0);
});

test('it is gone at the end of its life, and thinned to nothing before', () => {
  const p = puff({ x: 0, y: 5, z: 0, life: 3 });
  assert.equal(gone(p), false);
  run(p, 3.1);
  assert.equal(gone(p), true);
  const q = run(puff({ x: 0, y: 5, z: 0, heat: 0, life: 99 }), 20);
  assert.equal(gone(q), true, `a puff ${q.size.toFixed(1)} times as wide is too thin to draw`);
});

test('sea mist keeps the exact smoke material across a whole cycle and unrelated plumes', async () => {
  const { mistCap, cloudCap } = await import('../smoke.mjs');
  const first = mistCap(0, -.375, 1, .4);
  for (const light of [0, .44, 1]) for (const alpha of [0, .4, 1.8, 2.9, 7]) {
    for (let i = 0; i < 192; i++) {
      const seed = (i-65)/8;
      const expected = cloudCap(512+Math.round(light*7)*32+(seed+24)%24, alpha*.16);
      assert.deepEqual(mistCap(0, seed, light, alpha), expected);
    }
  }
  assert.equal(mistCap(0, 23.625, 1, .4), first);
});

test('the thinner the smoke, the later the picture', () => {
  assert.equal(level(1), 0);
  assert.equal(level(0.001), SMOKE.levels.length - 1);
  let was = -1;
  for (const d of [1, 0.5, 0.25, 0.12, 0.06, 0.03]) { const l = level(d); assert.ok(l >= was); was = l; }
});

test('a line through the middle is dark and one through the edge is clear; thin smoke is clear all through', () => {
  const lobes = [[0, 0, 0.3]];
  assert.ok(cover(through(lobes, 0, 0), 1) > 0.9);
  assert.ok(cover(through(lobes, 0.29, 0), 1) < 0.7);
  assert.ok(cover(through(lobes, 0, 0), 0.05) < 0.2);
  assert.equal(through(lobes, 0.4, 0), 0);
});

test('the screen is sixteen even steps', () => {
  const all = []; for (let j = 0; j < 4; j++) for (let i = 0; i < 4; i++) all.push(screenAt(i, j));
  assert.deepEqual(all.sort((a, b) => a - b).map((v) => Math.round(v * 32)), Array.from({ length: 16 }, (_, n) => 2 * n + 1));
});

test('the shared plume emits in sequence, travels downwind and dissipates on the room clock', async () => {
  const { smokeCloud } = await import('../smoke.mjs');
  const fx = { at: {x: 1, y: .2, z: 3}, start: 48, wind: {x: 2, y: 0, z: -1} };
  const calm = {...fx, wind: null}, life = 4.5;
  const early = smokeCloud(fx, .12, life), active = smokeCloud(fx, 2, life), still = smokeCloud(calm, 2, life);
  assert.equal(early.length, 1);
  assert.equal(active.length, 11);
  assert.deepEqual(active, smokeCloud(JSON.parse(JSON.stringify(fx)), 2, life));
  for (let i = 0; i < active.length; i++) {
    assert.ok(active[i].x > still[i].x && active[i].z < still[i].z);
    assert.ok(active[i].size > early[0].size);
  }
  assert.ok(smokeCloud(fx, life - .001, life).every(p => p.density < .001));
  assert.deepEqual(smokeCloud(fx, life, life), []);
});

test('pixel coverage has a soft, porous rim, changes over time and clears at zero density', async () => {
  const { cloudPixel } = await import('../smoke.mjs');
  const sample = (t, d, x, y, i) => cloudPixel(t,d,x,y,i,7,new Float32Array(4));
  const center = sample(0,.85,0,0,1), outer = sample(0,.85,.48,.1,1);
  assert.ok(center[3] > .5 && outer[3] < .13);
  assert.equal(sample(0,0,0,0,1)[3], 0);
  assert.notDeepEqual(sample(1,.85,0,0,1), center);
  const coverage = new Set(Array.from({length:64}, (_,i) => sample(.5,.75,.12,.04,i)[3]));
  assert.equal(coverage.size, 2);
});

test('the offshore fire has an emissive base and a cooler plume that thins downwind', async () => {
  const { fireColumn, cloudPixel } = await import('../smoke.mjs');
  const seconds = 1797206400;
  const mesh = fireColumn(seconds, 1);
  assert.equal(mesh.length, 2*18);
  assert.deepEqual(fireColumn(seconds+32, 1), mesh);
  const at = (t,x,y,day = 1) => {
    const code = -fireColumn(seconds+t, day)[3]-8;
    return cloudPixel(Math.floor(code)/24, (code%1-.125)/.75, x, y, 0, 0, new Float32Array(4));
  };
  const core = at(0,0,0,0), smoke = at(0,.2,.6);
  assert.ok(core[0]>.95 && core[1]>.95 && core[2]<.6 && core[3]>.98);
  assert.ok(smoke[0]<.35 && smoke[0]<smoke[2] && smoke[3]>.15);
  assert.ok(smoke[0]>at(0,.2,.6,0)[0]);
  assert.equal(at(0,.45,1)[3],0);
  assert.equal(at(0,-.33,.6)[3],0);
  assert.notDeepEqual(at(.33,.2,.6), smoke);
});

test('the burning wave has a hot core, a moving orange fringe and fading light on the water', async()=>{
  const {waveFireMark,cloudPixel}=await import('../smoke.mjs');
  const sample=(age,u,h)=>{
    const code=-waveFireMark(age)-8;
    return cloudPixel(Math.floor(code)/24,(code%1-.125)/.75,u,h,0,0,[]);
  };
  for (const age of [-18,-.1,0,7.5,9.5]) {
    const core=sample(age,.5,0);
    assert.ok(core[0]>.95 && core[1]>.55 && core[2]<.65 && core[3]>.95);
    for (const h of [-1,1]) assert.equal(sample(age,.5,h)[3],0);
    const glow=sample(age,.5,-.4);
    assert.ok(glow[0]>glow[1] && glow[1]>glow[2] && glow[3]>0 && glow[3]<.6);
    const row=t=>Array.from({length:80},(_,i)=>sample(t,.4+i/400,.45));
    const edge=row(age);
    assert.ok(edge.some(p=>p[3]>.85) && edge.some(p=>p[3]<.25));
    assert.notDeepEqual(edge,row(age+.25));
    assert.deepEqual(edge,row(age));
  }
});
