// 🛹 Each skateboard wheel is heard where it is (2026-12-05, @jeffrey: "wheels
// with actual sounds per wheel"): its own roll of noise through a band that
// rises with how fast that wheel turns, silent off the ground; a clack per
// truck as it lands, a scuff as the foot pushes, a pop as the tail snaps.
// One noise buffer for every wheel; four sources, filters and panners a board.
import { skateWheelSpots } from './skateboard-model.mjs';
import { SKATE } from './skateboard.mjs';

const boards = new Map(); // key → { wheels, spots, ground, stroke, flip, bail, asked }
let noise = null;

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

function boardVoice(sfx) {
  const a = sfx.audio, out = sfx.environmentOutput(), buffer = bufferOf(a);
  const wheels = [];
  for (let k = 0; k < 4; k++) {
    const src = a.createBufferSource(), band = a.createBiquadFilter(), gain = a.createGain(), pan = a.createPanner();
    src.buffer = buffer; src.loop = true;
    band.type = 'bandpass'; band.Q.value = 1.3; band.frequency.value = 300;
    gain.gain.value = 0;
    Object.assign(pan, { panningModel: 'equalpower', distanceModel: 'inverse', refDistance: 1.5, maxDistance: 50, rolloffFactor: 1.3 });
    src.connect(band).connect(gain).connect(pan).connect(out);
    src.start(a.currentTime, (k * .53) % 2); // (each its own stretch of the noise, so four wheels are not one)
    wheels.push({ src, band, gain, pan });
  }
  return { wheels, spots: [0, 1, 2, 3].map(() => ({ x: 0, y: 0, z: 0 })), ground: true, stroke: 0, flip: 0, bail: 0, asked: false };
}

// (Only a finite value is ever set: a board falling off the roof has no ground under it, and one NaN here threw in the frame and stopped rax drawing, 2026-12-05.)
const set = (param, value, t, k = .04) => { if (Number.isFinite(value) && Number.isFinite(t)) param.setTargetAtTime(value, t, k); };

// `p`: a body riding a skateboard (its `monowheel` state); `ground`: the board's floor height under it.
export function skateRoll(sfx, key, p, ground) {
  if (!sfx.ready || !sfx.audio?.createPanner) return;
  if (![p.x, p.z, p.yaw, ground].every(Number.isFinite)) return; // (off the edge, nothing under it: no wheel sounds)
  const a = sfx.audio, t = a.currentTime, ride = p.monowheel;
  let b = boards.get(key);
  if (!b) boards.set(key, b = boardVoice(sfx));
  b.asked = true;
  const heading = p.yaw * Math.PI / 180, slope = ride.slope || 0;
  skateWheelSpots(b.spots, p.x, ground, p.z, heading, slope, ride);
  const v = Math.abs(ride.speed || 0), lean = ride.lean || 0, contact = p.onGround ? 1 : 0;
  for (let k = 0; k < 4; k++) {
    const w = b.wheels[k], s = b.spots[k], side = k % 2 ? 1 : -1;
    // The outside wheels of a carve go faster than the inside ones, and bear more.
    const turn = v * (1 + side * lean * .18), load = 1 + side * lean * .35;
    set(w.pan.positionX, s.x, t); set(w.pan.positionY, s.y, t); set(w.pan.positionZ, s.z, t);
    set(w.band.frequency, 160 + 75 * turn, t, .06);
    set(w.src.playbackRate, .75 + .04 * Math.min(turn, 15), t, .08);
    set(w.gain.gain, contact * Math.min(1, turn / 5) ** .8 * .07 * Math.max(0, load), t, contact ? .05 : .012);
  }
  const at = b.spots[0];
  if (p.onGround && !b.ground) {
    // Down: the trucks clack, the nose's a beat after the tail's on a level landing.
    for (let i = 0; i < 2; i++) {
      const s = b.spots[i * 2];
      sfx.noise(.07, { place: { x: s.x, y: s.y, z: s.z }, volume: .06, from: 3200, to: 500, at: i * .014 });
    }
    sfx.voice(95, .09, { place: { x: at.x, y: at.y, z: at.z }, volume: .05, type: 'sine', slide: .6 });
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

// After the frame's asks: a board nobody rides now goes quiet and is let go.
export function skateRollEnd(sfx) {
  if (!boards.size) return;
  const t = sfx.audio?.currentTime || 0;
  for (const [key, b] of boards) {
    if (b.asked) { b.asked = false; continue; }
    for (const w of b.wheels) {
      w.gain.gain.setTargetAtTime(0, t, .03);
      w.src.stop(t + .2);
      w.src.onended = () => { w.src.disconnect(); w.band.disconnect(); w.gain.disconnect(); w.pan.disconnect(); };
    }
    boards.delete(key);
  }
}
