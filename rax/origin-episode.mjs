// Origin Bowl is staged on the room clock. The cast uses world.move, including
// normal wheel contact and trick scoring. Props never occupy a human's seat.
import { CFG, HZ, MAX_PLAYERS, STAGE_HALF, move, spawn } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { aim, turn } from './film/camera.mjs';

export const TITLE = 'Again!';
export const DURATION = 29 * HZ;
export const story = [
  [0.6, 'listen', 'Skater', 'Did you hear that?', 1.5],
  [3.8, 'wheels', 'Coach', 'It came from your wheels.', 2.1],
  [7, 'wish', 'Skater', 'I think it wants to fly.', 2.05],
  [11.3, 'height', 'Coach', 'How high?', 1.45],
  [14.8, 'sky', 'Skater', 'THAT high!', 1.45],
  [17, 'twice', 'Coach', 'Can it do that twice?', 2],
  [24, 'whisper', 'Skater', 'What did it say?', 1.6],
  [26.3, 'again', 'Coach', 'Again!', 1.7],
];
export const lines = story.map(([, id]) => id);

// At each cue the same drone starts travelling to its next camera mark.
const flightPlan = [
  [0, 'face', 0], [3.36, 'coach', 0.48], [5.34, 'wheels', 0.46],
  [10.81, 'coach', 0.63], [12.48, 'street', 0.58], [16.52, 'coach', 0.64],
  [18.17, 'rim', 0.64], [20.04, 'deck', 0.46], [21.06, 'rim', 0.49],
  [23.34, 'face', 0.55], [25.95, 'coach', 0.52],
];
const blend = (a, b, k) => a + (b - a) * k;

function dummy(seat, name, x, z, yaw) {
  return { ...spawn(seat), x, y: CFG.eyeHeight, z, yaw, pitch: 0, onGround: true, episodeRole: name };
}
function camera(mark, x, y, z, subject, focalLength, aperture, focusOffset = 0, clearance = 0.85) {
  // Keep the lens above the bank and its horizontal position inside the coping.
  const k = Math.min(1, (STAGE_HALF - 0.65) / (Math.hypot(x, z) || 1));
  const eye = { x: x * k, z: z * k };
  eye.y = Math.max(y, bowlHeight(eye.x, eye.z, STAGE_HALF) + clearance);
  const framingDistance = Math.hypot(subject.x - eye.x, subject.y - eye.y, subject.z - eye.z);
  const focusDistance = Math.max(0.25, framingDistance + focusOffset);
  return {
    id: 'camera drone', name: 'camera drone', mark, subject,
    ...eye,
    ...aim(eye, subject),
    focalLength,
    focusDistance,
    framingDistance,
    aperture,
    suspension: true,
  };
}
const limit = (v, bound) => Math.max(-bound, Math.min(bound, v));
function droneFlight() {
  let last, previous, from, velocity;
  const axes = ['x', 'y', 'z'];
  return (goal, elapsed, seconds) => {
    if (last && last.mark !== goal.mark) {
      from = last;
      velocity = axes.map(k => previous ? limit((last[k] - previous[k]) * HZ, 20) : 0);
    }
    let shot = goal;
    if (from && elapsed < seconds) {
      const u = elapsed / seconds, k = u * u * (3 - 2 * u);
      const carry = 0.12 * (1 - Math.exp(-elapsed / 0.12));
      const eye = {}, subject = {};
      for (const [i, axis] of axes.entries()) {
        eye[axis] = blend(from[axis] + velocity[i] * carry, goal[axis], k);
        subject[axis] = blend(from.subject[axis], goal.subject[axis], k);
      }
      const span = Math.hypot(goal.x - from.x, goal.z - from.z);
      eye.y += Math.min(1.45, span * 0.13) * Math.sin(Math.PI * u) ** 2;
      const focusOffset = blend(from.focusDistance - from.framingDistance, goal.focusDistance - goal.framingDistance, k);
      shot = camera(goal.mark, eye.x, eye.y, eye.z, subject,
        blend(from.focalLength, goal.focalLength, k), blend(from.aperture, goal.aperture, k), focusOffset, 0.22);
    } else {
      from = null;
    }
    if (last) {
      shot.yaw = last.yaw + limit(turn(last.yaw, shot.yaw), 330 / HZ);
      shot.pitch = last.pitch + limit(shot.pitch - last.pitch, 240 / HZ);
    }
    previous = last;
    last = shot;
    return shot;
  };
}
function mountedCamera(phase) {
  let last, speed = 0, tilt = 0, tiltVelocity = 0, focus = 0;
  return (shot, t) => {
    const rad = shot.yaw * Math.PI / 180;
    const lateral = last ? HZ * ((shot.x - last.x) * Math.cos(rad) - (shot.z - last.z) * Math.sin(rad)) : 0;
    const accel = (lateral - speed) * HZ;
    const pan = last ? turn(last.yaw, shot.yaw) * HZ : 0;
    // A heavy suspended camera banks against a change in travel, then swings back.
    const load = limit(-0.042 * accel - 0.009 * pan, 2.6);
    tiltVelocity += (65 * (load - tilt) - 8 * tiltVelocity) / HZ;
    tilt += tiltVelocity / HZ;
    const hum = (a, b) => Math.sin(t * a + phase) + 0.31 * Math.sin(t * b + phase * 2);
    const desired = 1 / shot.focusDistance;
    focus = last ? focus + (desired - focus) * (1 - Math.exp(-12 / HZ)) : desired;
    last = shot;
    speed = lateral;
    return { ...shot, focusDistance: 1 / focus, steadyYaw: shot.yaw, steadyPitch: shot.pitch,
      yaw: shot.yaw + 0.24 * hum(4.2, 11.4) - limit(0.006 * pan, 0.8),
      pitch: shot.pitch + 0.22 * hum(3.5, 9.6) + 0.13 * tilt,
      roll: (tilt + 0.38 * hum(3.1, 8.3)) * Math.PI / 180 };
  };
}
export function originEpisode(take, start, filmedAt = Date.now()) {
  const fly = droneFlight(), mount = mountedCamera(2.9);
  let rider = { ...dummy(MAX_PLAYERS, 'skater', 0, -6, 0), raxRadio: 82 };
  const coach = dummy(MAX_PLAYERS + 1, 'coach', -2, -4, 130);
  const prop = ['skateboard-episode', rider.x, rider.y, rider.z, 0, -1, -1];
  let flipped = 0,
    awardSeq,
    landing,
    steppedOff = false;
  let trackingZ = rider.z,
    trackingY = rider.y;
  return {
    step(tick, walls) {
      const n = tick - start,
        t = n / HZ;
      if (n >= DURATION) return null;
      if (rider.onGround) flipped = 0;
      const m = rider.monowheel;
      const jump = n === 14 * HZ;
      const flatFlip = t >= 14 && t < 15 && !rider.onGround && !flipped;
      const vert = t >= 18 && t < 24 && m?.pipe?.air && m.pipe.launchVy > 13;
      const flip = flatFlip || (vert && ((!flipped && rider.vy > 12) || (flipped === 1 && m.flip >= 0.99)));
      if (flip) flipped++;
      const stepOff = !steppedOff && t > 21.4 && rider.onGround && rider.bike;
      if (stepOff) {
        steppedOff = true;
        prop[1] = rider.x;
        prop[2] = rider.y;
        prop[3] = rider.z;
      }
      const cmd = {
        seq: n + 1,
        yaw: steppedOff ? aim(rider, coach).yaw : rider.yaw,
        pitch: 0,
        // (Kicks, with the stick eased back: held forward it is the throttle now, and let go the rider pumps the bowl by itself; both are too quick for this script's drone. Eased back, the board only rolls: skateboard.mjs.)
        fwd: steppedOff || !rider.bike ? 0 : t >= 18 && t < 23 ? 1 : -0.4, // (and forward for the run at the wall, as it was)
        right: 0,
        bike: n === 3 * HZ || stepOff,
        push: !steppedOff && ((t >= 5 && t < 7.2 && n % 34 === 0 && Math.abs(m?.speed || 0) < 7) || (t >= 18 && t < 23 && n % 5 === 0)),
        duck: t >= 13 && t <= 14,
        buttons: jump ? 1 : 0,
        flip: !!flip,
      };
      rider = move(rider, cmd, [], tick / HZ, walls, false, null, STAGE_HALF, prop);
      const look = { x: rider.x, y: rider.y - 0.65, z: rider.z };
      // Keep the coach in three-quarter profile while his eyeline follows the run.
      coach.yaw = Math.max(55, Math.min(120, aim(coach, look).yaw));
      const cue = story.findLast(([at]) => t >= at);
      const beatAge = cue ? t - cue[0] : 1;
      const rack = Math.max(0, 1 - beatAge / 0.58);
      const [depart, mark, travel] = flightPlan.findLast(([at]) => t >= at);
      trackingZ += (rider.z - trackingZ) * 0.24;
      trackingY += (rider.y - trackingY) * 0.16;
      const closing = t >= 23;
      const front = closing ? (aim(rider, coach).yaw * Math.PI) / 180 : 0;
      let goal;
      if (mark === 'face') {
        // A face single. Keep the mouth above the caption even at tape resolution.
        goal = camera(mark,
          rider.x + 1.8 * Math.sin(front + 0.28), rider.y + 0.02,
          rider.z + 1.8 * Math.cos(front + 0.28), { x: rider.x, y: rider.y - 0.04, z: rider.z }, 53, 1.25, 1.45 * rack);
      } else if (mark === 'wheels') {
        // Boom from the front wheels to just behind the shoulder without crossing the rider.
        const u = Math.max(0, Math.min(1, (t - 7.1) / 0.8));
        const mix = u * u * (3 - 2 * u);
        const blend = (a, b) => a + (b - a) * mix;
        const ground = rider.y - CFG.eyeHeight;
        goal = camera(mark,
          rider.x + blend(1.18, 0.64), blend(ground + 0.26, rider.y + 0.08), rider.z + blend(0.45, -1.02),
          { x: rider.x + 0.08 * mix, y: blend(ground + 0.17, rider.y - 0.36), z: rider.z + 1.55 * mix },
          blend(30, 23), blend(1.45, 2), 0, blend(0.22, 0.85));
        // The shoulder is in the foreground of the composition, in front of the aiming point.
        const shoulder = Math.hypot(goal.x - rider.x, goal.y - (rider.y - 0.22), goal.z - rider.z);
        goal.focusDistance = blend(goal.focusDistance, shoulder);
      } else if (mark === 'deck') {
        const deckY = rider.y - CFG.eyeHeight + 0.175;
        const zoom = Math.max(0, Math.min(1, (t - 20.42) / 0.45));
        goal = camera(mark, rider.x + 1.05, deckY - 1.1, rider.z + 1.7,
          { x: rider.x, y: deckY, z: rider.z }, 32 + 18 * zoom * zoom * (3 - 2 * zoom), 1.45, 0, 0.32);
      } else if (mark === 'street') {
        const ground = bowlHeight(rider.x, trackingZ, STAGE_HALF);
        goal = camera(mark, rider.x + 2.9, ground + 0.38, trackingZ + 0.7,
          { ...look, y: rider.y - 0.88 }, 22, 8, 0, 0.32);
      } else if (mark === 'rim') {
        const railZ = 0.71 * trackingZ;
        const x = -Math.sqrt(Math.max(1, 10.8 ** 2 - railZ ** 2));
        const rise = Math.max(0, Math.min(1, (-trackingZ - 3) / 9));
        const lensY = 3.7 + rise * 2.8 + Math.max(0, trackingY - CFG.eyeHeight) * 0.65;
        const subject = { ...look, y: look.y - Math.max(0, rider.y - 5) * 0.30 };
        const distance = Math.hypot(rider.x - x, rider.y - lensY, rider.z - railZ);
        goal = camera(mark, x, lensY, railZ, subject, Math.min(39, Math.max(24, distance * 3.15)), 6.3);
      } else {
        goal = camera(mark, -0.18, 1.8, -4.15, { x: coach.x, y: coach.y - 0.04, z: coach.z }, 53, 1.25, 1.45 * rack);
      }
      const lens = mount(fly(goal, t - depart, travel), t);
      if (rider.bikeAward && rider.bikeAward.seq !== awardSeq) {
        awardSeq = rider.bikeAward.seq;
        landing = { at: tick, name: rider.bikeAward.name };
      }
      coach.pitch = cue && t - cue[0] < 2.5 ? 5 * Math.sin(t * 8) : 0;
      const ramp = Math.max(0, Math.min(1, (t - 20.4) / 0.12, (21.12 - t) / 0.14));
      return {
        playbackRate: 1 - 0.54 * ramp * ramp * (3 - 2 * ramp),
        take,
        title: TITLE,
        filmedAt,
        tapAt: start + Math.round(0.22 * HZ),
        start,
        cast: [rider, { ...coach }],
        board: rider.bike ? null : prop,
        cameras: [lens],
        landing,
        active: 0,
        cue: cue && {
          at: start + cue[0] * HZ,
          id: cue[1],
          text: cue[3],
          speaker: cue[2],
          voice: cue[2] === 'Skater' ? cue[1] + '-prutti' : cue[1],
          seconds: cue[4],
        },
      };
    },
  };
}
