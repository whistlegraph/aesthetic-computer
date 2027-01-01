import test from 'node:test';
import assert from 'node:assert/strict';
import { BowlSampler } from '../bowl-sampler.mjs';
import { sampleBowl } from '../bowl-worker.mjs';
import { Wake } from '../bowl-wake.mjs';
import { voyage, oceanGrid, incomingWave, WASH_END } from '../bowl-ship.mjs';
import { paintWash, waveFire } from '../bowl-wash.mjs';
import { trampFloor } from '../tramp-bowl.mjs';
import { model, skinOf } from '../paint.mjs';
import { lifeMesh, RecordedSwimmer } from '../pool-life.mjs';

const start = Date.UTC(2026,11,13)/1000;

test('prepared geometry matches the live ocean and wave, including contact ripples and the drain', () => {
  const grid = oceanGrid(false,3), wake = new Wake();
  wake.push(2.3,-1.4,.9);
  wake.step(.065,3);
  let buffers;
  for (const age of [0,5.5,9,12,18,42,49,55,57,60,100,180]) {
    const tick = (start+age)*30, course = voyage(tick/30);
    const second = age%2 === 0;
    const p = sampleBowl({tick, ocean:true, second, height:wake.height, buffers});
    buffers = p.buffers;
    grid.update(course,{x:12,y:5,z:2},true,second ? trampFloor(course) : null);
    assert.deepEqual(buffers.sea,grid.vertices);
    assert.deepEqual(buffers.uv,grid.skin);
    if (course.surge || incomingWave(course.wash).age < WASH_END) {
      const mesh = model(m => paintWash(m,course,true,null,wake));
      assert.deepEqual(p.water,mesh);
      assert.deepEqual(p.skin,skinOf(mesh));
      assert.deepEqual(p.fire,waveFire(course));
    } else assert.equal(p.water,undefined);
  }
});

test('the wash alone can prepare both 60 Hz poses without changing headings or recording a detached buffer', () => {
  const at = 42.25;
  const sample = sampleBowl({tick:(start+51)*30, ocean:false, poseTime:at});
  assert.ok(sample.water.length && !sample.buffers.sea);
  assert.ok(sample.poses.turtle && sample.poses.goldfish);
  const films = [];
  for (const [kind,pair] of Object.entries(sample.poses)) {
    for (let i=0; i<2; i++) {
      const time = at + i/60;
      const exact = lifeMesh(kind,time).vertices.slice();
      assert.deepEqual(pair[i],exact);
      lifeMesh(kind,time+1);
      const {vertices} = lifeMesh(kind,time+.004,sample);
      assert.equal(vertices.poseRevision,time);
      assert.deepEqual(vertices,exact);
      films.push([new RecordedSwimmer(kind,vertices.poseRevision),exact]);
    }
    const late = lifeMesh(kind,at+.05,sample).vertices;
    assert.equal(late.poseRevision,at+.05);
  }
  structuredClone(sample,{transfer:[sample.buffers.school.buffer]});
  for (const [film,exact] of films) assert.deepEqual(film.mesh(),exact);
});

test('a slow worker never builds a queue, presents a stale sheet, or detaches a live buffer', () => {
  let job, stopped = 0;
  const worker = {
    postMessage(data,transfer) {
      assert.equal(job,undefined);
      job = structuredClone(data,{transfer});
    },
    finish() {
      const result = sampleBowl(job);
      job = undefined;
      worker.onmessage({data:structuredClone(result,{transfer:Object.values(result.buffers).map(a=>a.buffer)})});
    },
    terminate() { stopped++; },
  };
  const sampler = new BowlSampler(() => worker), tick = (start+17)*30;
  const read = n => sampler.sample(tick+n,true,false);
  assert.equal(read(0),undefined);
  assert.equal(read(1),undefined);
  worker.finish();
  assert.equal(read(2),undefined);
  worker.finish();
  const ready = read(3);
  assert.equal(ready.tick,tick+3);
  assert.ok(ready.water.length);
  worker.finish();
  assert.equal(read(3),ready);
  assert.ok(ready.water.length);
  assert.equal(read(4).tick,tick+4);
  assert.equal(ready.water.byteLength,0);
  worker.finish();
  assert.equal(sampler.sample(tick+5,true,true),undefined);
  worker.onerror();
  assert.equal(stopped,1);
  assert.equal(read(6),undefined);
  assert.equal(new BowlSampler(() => { throw Error('worker unavailable'); }).sample(tick),undefined);
});
