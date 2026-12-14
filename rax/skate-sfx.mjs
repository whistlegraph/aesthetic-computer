// 🛹 Each skateboard wheel is heard where it is (2026-12-05, @jeffrey: "wheels
// with actual sounds per wheel"): its own roll of noise through a band that
// rises with how fast that wheel turns, silent off the ground; a clack per
// truck as it lands, a scuff as the foot pushes, a pop as the tail snaps.
// One noise buffer for every wheel; four sources, filters and panners a board.
// 🎚️ Each wheel is its own wheel and the deck is its own thing (2026-12-06, @jeffrey:
// "can we make each skatewheel and board its own sound"): every wheel has its own
// band, its own stretch of grain and a bearing that sings at its own pitch as it
// spins; the deck hums low under them, louder with the rider's weight down on it.
import { skateWheelSpots } from './skateboard-model.mjs';
import { SKATE } from './skateboard.mjs';
import { heard, sightBus, sightDrop, sightOpen } from './sound-sight.mjs';

// [band's pitch, its sharpness, the grain's speed, the bearing's pitch]: front left, front right, back left, back right.
const WHEELS = [[1, 1.3, 1, 1], [1.13, 1.9, 1.06, 1.045], [.9, 1.1, .94, .96], [1.21, 2.3, 1.11, 1.09]];
const boards = new Map(); // key → { wheels, spots, ground, stroke, flip, bail, asked }
let noise = null;

// One decoded copy of the park's native two-second loop per audio context.
const parkLoops = new WeakMap();
function parkLoop(a) {
  let entry = parkLoops.get(a);
  if (!entry || (!entry.buffer && performance.now() >= entry.retry)) {
    entry = { buffer: null, retry: Infinity };
    parkLoops.set(a, entry);
    fetch(new URL('./sounds/park-wheels.wav', import.meta.url))
      .then(response => {
        if (!response.ok) throw new Error('park wheel loop unavailable');
        return response.arrayBuffer();
      })
      .then(data => a.decodeAudioData(data))
      .then(buffer => { entry.buffer = buffer; })
      .catch(() => { entry.retry = performance.now() + 10000; });
  }
  return entry.buffer;
}

function bufferOf(a) {
  if (noise?.sampleRate === a.sampleRate) return noise;
  // Pink-ish: rolling on marble is grain, not hiss.
  const rate = a.sampleRate, length = rate * 2, data = new Float32Array(length);
  let b0 = 0, b1 = 0, b2 = 0;
  for (let i = 0; i < length; i++) {
    const w = Math.random() * 2 - 1;
    b0 = .99765 * b0 + w * .099; b1 = .963 * b1 + w * .2965; b2 = .57 * b2 + w * 1.0527;
    data[i] = (b0 + b1 + b2 + w * .1848) * .18;
  }
  noise = a.createBuffer(1, length, rate);
  noise.copyToChannel(data, 0);
  return noise;
}

function boardVoice(sfx, key, microphone) {
  const a = sfx.audio, out = sightBus(a, 'board:' + key, microphone || sfx.environmentOutput()), buffer = bufferOf(a); // 👂 (the whole board through one gain: sound-sight.mjs)
  const wheels = [];
  for (let k = 0; k < 4; k++) {
    const src = a.createBufferSource(), band = a.createBiquadFilter(), gain = a.createGain(), pan = a.createPanner();
    src.buffer = buffer; src.loop = true;
    band.type = 'bandpass'; band.Q.value = 1.3; band.frequency.value = 300;
    gain.gain.value = 0;
    Object.assign(pan, { panningModel: 'equalpower', distanceModel: 'inverse', refDistance: 1.5, maxDistance: 50, rolloffFactor: 1.3 });
    src.connect(band).connect(gain).connect(pan).connect(out);
    src.start(a.currentTime, (k * .53) % 2); // (each its own stretch of the noise, so four wheels are not one)
    // (Its bearing: a thin tone through the wheel's own place in the room.)
    const ring = a.createOscillator(), ringGain = a.createGain();
    ring.type = 'triangle'; ring.frequency.value = 60; ringGain.gain.value = 0;
    ring.connect(ringGain).connect(pan);
    ring.start(a.currentTime);
    wheels.push({ src, band, gain, pan, ring, ringGain });
  }
  // (The deck: the same grain, low and through a wooden resonance, where the board's middle is.)
  const deck = { src: a.createBufferSource(), band: a.createBiquadFilter(), gain: a.createGain(), pan: a.createPanner() };
  deck.src.buffer = buffer; deck.src.loop = true; deck.src.playbackRate.value = .5;
  deck.band.type = 'bandpass'; deck.band.Q.value = 4; deck.band.frequency.value = 115;
  deck.gain.gain.value = 0;
  Object.assign(deck.pan, { panningModel: 'equalpower', distanceModel: 'inverse', refDistance: 1.5, maxDistance: 50, rolloffFactor: 1.3 });
  deck.src.connect(deck.band).connect(deck.gain).connect(deck.pan).connect(out);
  deck.src.start(a.currentTime, 1.31);
  return { wheels, deck, spots: [0, 1, 2, 3].map(() => ({ x: 0, y: 0, z: 0 })), ground: true, stroke: 0, flip: 0, bail: 0, asked: false };
}

// (Only a finite value is ever set: a board falling off the roof has no ground under it, and one NaN here threw in the frame and stopped rax drawing, 2026-12-05.)
const set = (param, value, t, k = .04) => { if (Number.isFinite(value) && Number.isFinite(t)) param.setTargetAtTime(value, t, k); };

export function skateClack(sfx, tail, nose) {
  for (const [i, spot] of [tail, nose].entries()) {
    sfx.noise(.07, { place:{x:spot.x,y:spot.y,z:spot.z}, volume:.06, from:3200, to:500, at:i*.014 });
  }
  sfx.voice(95,.09,{place:{x:tail.x,y:tail.y,z:tail.z},volume:.05,type:'sine',slide:.6});
}

// Keep the same wheels, bearings and deck playing across a dismount.
// While a predicted jump is ahead of the room, use the last ridden frame.
export function skateRoom(sfx, bikes, riders, seat, player, eyeHeight, mic, rate) {
  if (!sfx.ready) return;
  for (let i = 0; i < riders.length; i++) {
    const predicted = i === seat && player?.monowheel?.type === 'skateboard';
    const q = predicted ? player : riders[i];
    if (!q?.alive || q.monowheel?.type !== 'skateboard') continue;
    const row = bikes?.find(b => b[5] === i);
    const id = row?.[0] ?? i;
    skateRoll(sfx, mic ? 'camera-' + id : id, q, q.y - eyeHeight, mic, rate);
  }
  for (const row of bikes || []) {
    const [id, x, y, z, yaw, rider, , coast] = row;
    if (rider >= 0 || !coast || !Number.isFinite(coast.speed)) continue;
    const deck = { x, z, yaw, onGround: coast.onGround, monowheel: coast, riderless: true };
    skateRoll(sfx, mic ? 'camera-' + id : id, deck, y - eyeHeight, mic, rate);
  }
}

// `p`: a rider or an empty rolling deck. `ground`: the board's floor height under it.
export function skateRoll(sfx, key, p, ground, microphone = null, rate = 1) {
  if (!sfx.ready || !sfx.audio?.createPanner) return;
  if (![p.x, p.z, p.yaw, ground].every(Number.isFinite)) return; // (off the edge, nothing under it: no wheel sounds)
  const a = sfx.audio, t = a.currentTime, ride = p.monowheel;
  let b = boards.get(key);
  if (!b) boards.set(key, b = boardVoice(sfx, key, microphone));
  b.asked = true;
  const heading = p.yaw * Math.PI / 180, slope = ride.slope || 0;
  skateWheelSpots(b.spots, p.x, ground, p.z, heading, slope, ride);
  const v = Math.abs(ride.speed || 0), lean = ride.lean || 0, contact = p.onGround ? 1 : 0;
  for (let k = 0; k < 4; k++) {
    const w = b.wheels[k], s = b.spots[k], side = k % 2 ? 1 : -1;
    // The outside wheels of a carve go faster than the inside ones, and bear more.
    const turn = v * (1 + side * lean * .18), load = 1 + side * lean * .35;
    set(w.pan.positionX, s.x, t); set(w.pan.positionY, s.y, t); set(w.pan.positionZ, s.z, t);
    const [tone, sharp, grain, sing] = WHEELS[k];
    set(w.band.frequency, (160 + 75 * Math.min(turn, 30)) * tone, t, .06);
    set(w.band.Q, sharp, t, .2);
    set(w.src.playbackRate, (.75 + .04 * Math.min(turn, 15)) * grain * rate, t, .08);
    set(w.gain.gain, contact * Math.min(1, turn / 5) ** .8 * .07 * Math.max(0, load), t, contact ? .05 : .012);
    // (The bearing turns with the wheel, on the ground or in the air: it winds down slowly after a pop.)
    set(w.ring.frequency, Math.min(2400, 55 + turn / (2 * Math.PI * SKATE.wheel) * 7 * sing), t, contact ? .05 : .5);
    set(w.ringGain.gain, Math.min(1, turn / 12) * .006, t, .1);
  }
  const mid = { x: (b.spots[0].x + b.spots[3].x) / 2, y: (b.spots[0].y + b.spots[3].y) / 2, z: (b.spots[0].z + b.spots[3].z) / 2 };
  set(b.deck.pan.positionX, mid.x, t); set(b.deck.pan.positionY, mid.y, t); set(b.deck.pan.positionZ, mid.z, t);
  if (!b.roll) {
    const buffer = parkLoop(a);
    if (buffer) {
      const src = a.createBufferSource(), gain = a.createGain();
      src.buffer = buffer;
      src.loop = true;
      gain.gain.value = 0;
      src.connect(gain).connect(b.deck.pan);
      src.start();
      b.roll = { src, gain };
    }
  }
  if (b.roll) {
    const amount = Math.min(1, v / 32);
    set(b.roll.src.playbackRate, (.55 + 1.35 * (.03 + .17 * amount)) * rate, t);
    const volume = (.006 + Math.sqrt(amount) * .055) * Math.min(1, Math.max(0, (v - .3) / 1.5));
    set(b.roll.gain.gain, contact * volume * (microphone ? 1.45 : 1), t, contact ? 1/12 : 1/45);
  }
  set(b.deck.band.frequency, 105 + 3 * Math.min(v, 30) + (ride.crouched ? -18 : 0), t, .1);
  set(b.deck.gain.gain, contact * Math.min(1, v / 8) * (ride.crouched ? .1 : .06) * (1 + Math.abs(lean) * .5), t, contact ? .06 : .02);
  if (sightOpen()) heard('board:' + key, 'board', mid, contact * Math.min(1, v / 8), { owner: p.riderless ? null : p.seat ?? key, can: true }); // 👂
  const at = b.spots[0];
  if (p.onGround && !b.ground) {
    skateClack(sfx, at, b.spots[2]);
  } else if (!p.onGround && b.ground && (p.vy || 0) > 1) {
    sfx.noise(.045, { place: { x: at.x, y: at.y, z: at.z }, volume: .07, from: 4200, to: 900 }); // (the tail's pop)
  }
  const stroke = ride.stroke || 0;
  if (stroke >= SKATE.kickAt && (b.stroke < SKATE.kickAt || b.stroke > stroke))
    sfx.noise(.16, { place: { x: p.x, y: ground + .05, z: p.z }, volume: .04, from: 1500, to: 280 }); // the shoe on marble
  if ((ride.flip || 0) > 0 && !(b.flip > 0)) sfx.voice(210, .06, { place: { x: at.x, y: at.y, z: at.z }, volume: .035, type: 'triangle', slide: 1.4 });
  if ((ride.bail || 0) > b.bail) sfx.noise(.34, { place: { x: p.x, y: ground + .1, z: p.z }, volume: .06, from: 900, to: 160 }); // a bail scrapes
  b.ground = !!p.onGround; b.stroke = stroke; b.flip = ride.flip || 0; b.bail = ride.bail || 0;
}

// Fade and release stopped decks and boards that left the room.
export function skateRollEnd(sfx) {
  if (!boards.size) return;
  const t = sfx.audio?.currentTime || 0;
  for (const [key, b] of boards) {
    if (b.asked) { b.asked = false; continue; }
    for (const w of b.wheels) {
      w.gain.gain.setTargetAtTime(0, t, .03);
      w.ringGain.gain.setTargetAtTime(0, t, .03);
      w.src.stop(t + .2); w.ring.stop(t + .2);
      w.src.onended = () => { w.src.disconnect(); w.band.disconnect(); w.gain.disconnect(); w.ring.disconnect(); w.ringGain.disconnect(); w.pan.disconnect(); };
    }
    if (b.roll) {
      const { src, gain } = b.roll;
      gain.gain.setTargetAtTime(0, t, .025);
      src.stop(t + .18);
      src.onended = () => { src.disconnect(); gain.disconnect(); };
    }
    const d = b.deck;
    d.gain.gain.setTargetAtTime(0, t, .03);
    d.src.stop(t + .2);
    d.src.onended = () => { d.src.disconnect(); d.band.disconnect(); d.gain.disconnect(); d.pan.disconnect(); };
    boards.delete(key); sightDrop('board:' + key);
  }
}
