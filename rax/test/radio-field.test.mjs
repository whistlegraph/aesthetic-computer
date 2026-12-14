import test from 'node:test';
import assert from 'node:assert/strict';
import { projectRadio, RADIO_RADIUS, radioFalloff, radioTravel, radioClock } from '../radio-field.mjs';

test('a photographed radio stays in world coordinates as the eye moves, rolls and shifts', () => {
  const radio = {origin:{x:8,y:1,z:2}, pressure:-.4, clock:1.25};
  const camera = {eye:{x:2,y:3,z:-5}, right:[1,0,0], up:[0,1,0], forward:[0,0,1], sx:2, sy:3, stretch:.5, card:true, shiftX:.1, shiftY:-.6};
  const a = projectRadio(camera,radio);
  assert.deepEqual(a.radioSource,[6,-2,7,RADIO_RADIUS]);
  assert.ok(Math.abs(a.radioProject[0]-.1) < 1e-12 && Math.abs(a.radioProject[1]+.4) < 1e-12);
  assert.deepEqual(a.radioProject.slice(2),[-.4,1.25]);
  const rolled = {...camera, right:[0,1,0], up:[-1,0,0]};
  assert.deepEqual(projectRadio(rolled,radio).radioSource,[-2,-6,7,RADIO_RADIUS]);
  assert.equal(projectRadio(camera,{...radio, pressure:0}).radioSource,null);
});

test('radio energy attenuates in metres and reaches zero at its boundary', () => {
  const sample = t => radioTravel(1.3,1,.6,radioClock(t),.9);
  assert.ok(Math.abs(sample(100000) - sample(100000 + 25 * 2*Math.PI / 6)) < 1e-10);
  assert.equal(radioFalloff(0),1);
  assert.equal(radioFalloff(RADIO_RADIUS / 2),.5);
  assert.equal(radioFalloff(RADIO_RADIUS),0);
  assert.equal(radioTravel(RADIO_RADIUS*2,1,.6,1,.1),0);
  assert.notEqual(radioTravel(1,1,.6,1,.1),radioTravel(1,1,.6,1.1,.1));
});

test('the pool TV stays rigid and the ripple resumes beyond its housing', () => {
  const move = (d, inner) => radioTravel(d,1,.6,1,.9,inner);
  for (const d of [0,.5,1]) assert.equal(Math.abs(move(d,1)),0);
  assert.ok(Math.abs(move(1.25,1) - move(1.25)/2) < 1e-10);
  assert.equal(move(1.5,1),move(1.5));
});
