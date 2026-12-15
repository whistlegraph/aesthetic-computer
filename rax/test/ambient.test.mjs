// 🌫️ The bed under everything (sfx.mjs ambientMix): finite and in range whatever the world hands it, and moving the right way.
import test from 'node:test';
import assert from 'node:assert/strict';
import { WALK } from '../bowl-walk.mjs';
import { Sfx, edgeProximity, ambientMix, AMBIENT_RANGE as R } from '../sfx.mjs';

const ranges = {
  'wind.freq': R.wind, 'whistle.freq': R.whistle, 'city.freq': R.city, 'rush.freq': R.rush, 'rain.freq': R.rain,
  'drone.freq': R.drone, 'rub.freq': [26, 70], 'whistle.pan': [-0.8, 0.8],
  'wind.q': R.q, 'whistle.q': R.q,
};
function check(mix, label) {
  const seen = [];
  const walk = (o, path) => { for (const [k, v] of Object.entries(o)) typeof v === 'object' ? walk(v, path ? `${path}.${k}` : k) : seen.push([path ? `${path}.${k}` : k, v]); };
  walk(mix, '');
  for (const [name, v] of seen) {
    assert.ok(typeof v === 'number' && Number.isFinite(v), `${label}: ${name} is ${v}`);
    const [lo, hi] = name.endsWith('.gain') ? R.gain : name === 'tension' ? R.tension : ranges[name];
    assert.ok(v >= lo && v <= hi, `${label}: ${name} = ${v} outside ${lo}..${hi}`);
  }
}
const base = { time: 100, wind: 5, gust: 8, rain: 0, snow: 0, height: 4, exposure: 0.5, day: 0.6, speed: 0, fall: 0, near: Infinity, heads: 0, waiting: 0, health: 100 };

test('the bowl warns at the outer rail and stays quiet at the pool lip',()=>{
  const ship = {ship:true,round:WALK.inner};
  const at = r => edgeProximity(ship,.6*r,.8*r);
  const wind = r => ambientMix({...base,exposure:1,wind:14,rail:at(r)}).whistle.gain;
  for (const r of [0,WALK.inner-1,WALK.inner,WALK.outer]) {
    assert.equal(at(r),0);
    assert.equal(wind(r),0);
  }
  assert.ok(at(WALK.railAt-1)>0);
  assert.ok(at(WALK.railAt-.3)>at(WALK.railAt-1));
  assert.ok(wind(WALK.railAt-.3)>0);
  assert.equal(edgeProximity(ship,WALK.railAt,0),1);
  assert.ok(edgeProximity({xMax:12,zMax:10},0,9)>0);
  assert.equal(edgeProximity({round:12},10,0),0);
});

test('at sea the surf brightens over a crest and replaces the traffic hum',()=>{
  const low=ambientMix({...base,surf:.1}),high=ambientMix({...base,surf:1});
  check(low,'trough'); check(high,'crest');
  assert.equal(low.drone.gain,0);
  const dry=ambientMix(base);
  assert.ok(Math.abs(high.city.gain-.013)<1e-6);
  assert.ok(Math.abs(high.wind.gain-dry.wind.gain-.006)<1e-6);
  assert.ok(Math.abs(high.rain.gain-dry.rain.gain-.003)<1e-6);
  for(const band of ['wind','city','rain']) assert.ok(high[band].gain>low[band].gain);
  assert.ok(high.wind.freq>low.wind.freq);
  assert.deepEqual(ambientMix({...base,surf:NaN}),ambientMix(base));
});

test('finite and in range for missing, broken and extreme input', () => {
  check(ambientMix(), 'nothing');
  check(ambientMix({}), 'empty');
  check(ambientMix(null ?? undefined), 'undefined');
  const bad = [NaN, undefined, null, Infinity, -Infinity, 1e300, -1e300, 0, 'gale', {}];
  const keys = [...Object.keys(base), 'side'];
  for (const k of keys) for (const v of bad) check(ambientMix({ ...base, [k]: v }), `${k}=${String(v)}`);
  for (const v of bad) check(ambientMix(Object.fromEntries(keys.map((k) => [k, v]))), `all=${String(v)}`);
  check(ambientMix({ ...base, wind: 1e9, gust: 1e9, rain: 1, snow: 1, speed: 1e6, fall: 1e6, near: 0, heads: 1e6, waiting: 1, health: 0, exposure: 1, time: 1e15 }), 'everything at once');
  for (let t = 0; t < 3000; t += 7.3) check(ambientMix({ ...base, time: t }), `time ${t}`);
});

test('the wind grows with the wind, the open and the height of the gusts', () => {
  const calm = ambientMix({ ...base, wind: 0, gust: 0 }), windy = ambientMix({ ...base, wind: 12, gust: 16 });
  assert.ok(windy.wind.gain > calm.wind.gain * 2 && windy.wind.freq > calm.wind.freq);
  const sheltered = ambientMix({ ...base, wind: 10, exposure: 0 }), open = ambientMix({ ...base, wind: 10, exposure: 1 });
  assert.ok(open.wind.gain > sheltered.wind.gain);
  assert.equal(sheltered.whistle.gain, 0, 'no whistle in the lee');
  assert.ok(open.whistle.gain > 0, 'a whistle over an open edge');
  assert.ok(ambientMix({ ...base, wind: 14, exposure: 1 }).whistle.freq > ambientMix({ ...base, wind: 6, exposure: 1 }).whistle.freq, 'it climbs with the air');
  assert.equal(ambientMix({ ...base, wind: 1, exposure: 1 }).whistle.gain, 0, 'and is not there in a breath of air');
});

test('the city is below, busier by day; the drone is lower by night', () => {
  assert.ok(ambientMix({ ...base, height: 0 }).city.gain > ambientMix({ ...base, height: 30 }).city.gain);
  assert.equal(ambientMix({ ...base, height: 60 }).city.gain, 0);
  assert.ok(ambientMix({ ...base, day: 1 }).city.gain > ambientMix({ ...base, day: 0 }).city.gain);
  const night = ambientMix({ ...base, day: 0, time: 0 }), noon = ambientMix({ ...base, day: 1, time: 0 });
  assert.ok(night.drone.freq < noon.drone.freq && night.drone.gain > noon.drone.gain);
});

test('the body rushes with speed and a fall; rain is heard', () => {
  assert.equal(ambientMix(base).rush.gain, 0);
  assert.ok(ambientMix({ ...base, speed: 10 }).rush.gain > ambientMix({ ...base, speed: 4 }).rush.gain);
  assert.ok(ambientMix({ ...base, fall: 20 }).rush.freq > ambientMix({ ...base, fall: 5 }).rush.freq);
  assert.equal(ambientMix(base).rain.gain, 0);
  assert.ok(ambientMix({ ...base, rain: 1 }).rain.gain > ambientMix({ ...base, rain: 0.3 }).rain.gain);
});

test('danger is tension: heads near, a wave waiting, health low', () => {
  const calm = ambientMix(base);
  assert.equal(calm.tension, 0);
  assert.equal(calm.rub.gain, 0, 'no rub when nothing is wrong');
  assert.ok(ambientMix({ ...base, near: 5, heads: 3 }).tension > ambientMix({ ...base, near: 20, heads: 3 }).tension);
  assert.ok(ambientMix({ ...base, near: 8, heads: 6 }).tension > ambientMix({ ...base, near: 8, heads: 1 }).tension);
  assert.ok(ambientMix({ ...base, waiting: 1 }).tension > 0);
  assert.ok(ambientMix({ ...base, health: 10 }).tension > ambientMix({ ...base, health: 50 }).tension);
  assert.equal(ambientMix({ ...base, health: undefined }).tension, 0, 'no body, no hurt');
  const tense = ambientMix({ ...base, near: 3, heads: 8, health: 5, waiting: 1 });
  assert.ok(tense.tension > 0.9 && tense.rub.gain > 0 && tense.drone.freq < calm.drone.freq);
});

test('shots and deaths lower the environment on the audio clock, and repeated events renew the hold', () => {
  const sfx = new Sfx(), calls = [];
  const gain = {
    cancelAndHoldAtTime: (t) => calls.push(['hold', t]),
    setTargetAtTime: (...args) => calls.push(args),
  };
  sfx.audio = { state: 'running', currentTime: 2, createGain: () => ({ gain, connect() {} }) };
  sfx.noise = sfx.voice = () => {};
  sfx.smash = () => null;
  sfx.shot();
  sfx.audio.currentTime = 2.1;
  sfx.frag();
  for (const [i, t] of [2, 2.1].entries()) {
    const [hold, dip, release] = calls.slice(i * 3, i * 3 + 3);
    assert.deepEqual(hold, ['hold', t]);
    assert.ok(dip[0] < 0.3 && dip[1] === t && dip[2] <= 0.01);
    assert.ok(release[0] === 1 && release[1] >= t + 0.15 && release[2] < 0.5);
  }
});

test('rain patters in uneven clusters and passing traffic swells more slowly', () => {
  const levels = Array.from({ length: 150 }, (_, i) => ambientMix({ ...base, rain: 1, time: i / 10 }));
  for (const name of ['city', 'rain']) {
    const gains = levels.map(m => m[name].gain);
    assert.ok(Math.max(...gains) > 1.8 * Math.min(...gains));
  }
  assert.equal(ambientMix({ ...base, rain: 0 }).rain.gain, 0);
});

test('quiet: every layer at its loudest together stays under a pistol chip voice', () => {
  // (shot: the pistol's chip note alone is 0.014 before MASTER; the report over it is louder still.)
  const loud = ambientMix({ ...base, wind: 30, gust: 40, rain: 1, height: 0, exposure: 1, day: 1, speed: 30, fall: 40, near: 0, heads: 20, health: 0, waiting: 1 });
  const sum = ['wind', 'whistle', 'city', 'rush', 'rain', 'drone', 'rub'].reduce((n, k) => n + loud[k].gain, 0);
  assert.ok(sum < 0.08, `sum of gains ${sum.toFixed(4)}`);
  assert.ok(ambientMix(base).wind.gain < 0.014, 'a usual day is under the chip');
});

test('the wind filter drifts between gusts without a short repeating period', () => {
  const at = (t) => ambientMix({ ...base, wind: 8, exposure: 1, time: t }).wind.freq;
  for (const p of [1, 2, 4, 15, 30]) {
    let same = 0;
    for (let t = 0; t < 600; t += 3.1) if (Math.abs(at(t) - at(t + p)) < 1e-3) same++;
    assert.ok(same < 5, `no repeat every ${p}s`);
  }
});
