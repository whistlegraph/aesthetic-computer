// @prutti counts them in. Both eyes and a drone cover the jump; each face gets a second in the fall.
import { CLIFF, DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';

// Stand a stride back from the lip to build outward speed before takeoff.
const JEFFREY = [-1, CLIFF.lip - 0.95], EDGE = [1, JEFFREY[1]], START = [1.4, -7.6];
const EYE = { kind: 'eye', who: 'prutti', focalLength: 18, shake: 0.5, float: 1.1, turn: 9, within: false };

const JEFFREY_EYE = { ...EYE, who: 'jeffrey' };
const DRONE = { kind: 'follow', who: 'jeffrey', ahead: 1, back: -1, side: -4.5, up: 0, lookY: -0.55, focalLength: 26, within: false };

// The reverse angles look back along the divers’ shared eyeline, just inside the other diver’s reach.
const head = (who) => ({ kind: 'follow', who, back: -0.94, side: 0.14, up: -0.09, lookY: -0.13, focalLength: 48, within: false });

// 👀 One keeps their eyes on someone (aim eased after them) until `stop()`: `at` is how far under that one's eyes to look.
function watch(actor, who, at = 0) {
  const timer = setInterval(() => {
    const me = actor.me, them = who.me;
    if (!me || !them) return;
    const want = aim(me, { x: them.x, y: them.y - at, z: them.z });
    actor.control.yaw = (actor.control.yaw + turn(actor.control.yaw, want.yaw) * 0.2 + 360) % 360;
    actor.control.pitch += (Math.max(-85, Math.min(85, want.pitch)) - actor.control.pitch) * 0.2;
  }, 1000 / 30);
  return () => clearInterval(timer);
}
// 👁️ The eyes, eased over `seconds`, to a point [x, y, z] (y in the room's metres).
async function lookAt(actor, [x, y, z], seconds = 0.5) {
  const me = actor.me, want = aim(me, { x, y, z });
  const from = { yaw: actor.control.yaw, pitch: actor.control.pitch }, steps = Math.max(1, Math.round(seconds * 30));
  for (let i = 1; i <= steps; i++) {
    const k = i / steps, e = k < 0.5 ? 2 * k * k : 1 - (-2 * k + 2) ** 2 / 2;
    actor.control.yaw = (from.yaw + turn(from.yaw, want.yaw) * e + 360) % 360;
    actor.control.pitch = from.pitch + (Math.max(-85, Math.min(85, want.pitch)) - from.pitch) * e;
    await new Promise((r) => setTimeout(r, (seconds * 1000) / steps));
  }
}

export default {
  name: 'dive-group',
  size: [1080, 1920],
  fps: 60,
  captions: 'words',
  look: 'tape',
  hour: 16.8,
  tagScale: 3,
  room: DIVE_ROOM,
  handles: ['jeffrey', 'prutti'],
  voices: { jeffrey: 'jeffrey', prutti: 'prutti' },
  lines: [
    ['prutti', "bro. that's like forty meters."],
    ['prutti', "you're not gonna do it."],
    ['jeffrey', "i'm gonna do it."],
    ['prutti', 'three. two. one!'],
    ['prutti', 'LETS GOOOOO!', { scream: true }],
  ],
  radio: { who: 'jeffrey', station: 'kpbj' },
  colors: {
    prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })),
  },
  async direct({ cast, camera, card, mark, line, cue, ramp, wait, roll, fade, tags, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.15, wind: 3 });
    await camera.cut(DIVE_ROOM);
    const jeffrey = await cast('jeffrey', { room: DIVE_ROOM, at: JEFFREY, facing: 0 });
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: START, facing: 0 });
    await camera.sees('prutti');
    jeffrey.control.pitch = -30;

    // Warm the water and spray before recording the fall.
    for (const [at, look] of [[[0, -36, 2], [0, -40, 12]], [[0, -38, 14], [0, -36, 0]], [[3, -39, 8], [-4, -40, 4]]]) {
      camera.shot({ kind: 'still', at, look, focalLength: 18, within: false });
      await wait(0.9);
    }

    prutti.control.yaw = aim(prutti.me, { x: EDGE[0], y: prutti.me.y, z: EDGE[1] }).yaw;
    camera.shot(EYE);
    fade(1, 0);
    await wait(0.4);
    await roll();
    fade(0, 0.8);
    await prutti.walkTo(EDGE[0], CLIFF.lip - 0.12, { pace: 0.3, within: 0.06, turnFirst: 0.2 });
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, CLIFF.lip + 17], 0.7);
    await wait(0.35);
    await line(prutti, "bro. that's like forty meters.");
    // Back off the lip without turning our back on the drop.
    prutti.control.fwd = -0.22;
    for (let i = 0; i < 100 && prutti.me.z > EDGE[1] + 0.06; i++) await wait(1 / 60);
    prutti.control.fwd = 0;
    const followJeffrey = watch(prutti, jeffrey);
    const followPrutti = watch(jeffrey, prutti);
    try {
      await wait(0.9);
      await line(prutti, "you're not gonna do it.");
      tags(false);
      camera.shot({ ...EYE, focalLengthTo: 84, seconds: 0.85 });
      await line(jeffrey, "i'm gonna do it.");
      await wait(0.20);
      camera.shot({ ...EYE, focalLength: 84, focalLengthTo: 18, seconds: 0.45 });
      await line(prutti, 'three. two. one!');

      // Opposite strafe inputs carry both north while they face each other.
      jeffrey.control.right = 1;
      prutti.control.right = -1;
      await wait(0.075);
      tags(false);
      camera.shot(JEFFREY_EYE);
      jeffrey.jump();
      prutti.jump();
      const shout = line(prutti, 'LETS GOOOOO!');
      await ramp(0.50, 0.3);
      jeffrey.control.right = 0;
      prutti.control.right = 0;
      await wait(0.46);
      camera.shot(EYE);
      await wait(0.48);
      camera.shot(DRONE);
      await shout;

      // Let the shouted line finish before the two fall screams open their mouths.
      const divers = [jeffrey, prutti];
      for (const diver of divers) cue('scream', diver);
      await ramp(0.05, 0.25);
      camera.shot(head('prutti'));
      await wait(1);
      camera.shot(head('jeffrey'));
      await wait(1);

      camera.shot(DRONE);
      await ramp(1, 0.3);
      const wet = new Set();
      for (let i = 0; i < 480 && wet.size < divers.length; i++) {
        for (const diver of divers) {
          if (!diver.me?.swimming || wet.has(diver)) continue;
          wet.add(diver);
          diver.control.right = 0;
          cue('splash', diver);
          cue('underwaterCry', diver);
          diver.tuck(true);
        }
        await wait(1 / 60);
      }
      if (wet.size !== divers.length) throw Error('Both divers must reach the water');
      // Stay with both bodies as their momentum takes them below the waterline.
      camera.shot({ ...DRONE, up: -0.65, lookY: -0.35, side: -3.6 });
      await wait(2.15);
      for (const diver of divers) {
        cue('breath', diver);
        diver.tuck(false);
      }
      camera.shot(EYE);
      await wait(0.9);
      await card('dive', '', 1.5);
      await mark('', 3.2);
      await fade(1, 0.8);
    } finally {
      followJeffrey();
      followPrutti();
    }
  },
};
