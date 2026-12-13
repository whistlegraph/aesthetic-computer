// 🤿 "dive-on-two": a rehearsal of the two-up dive (dive-group) for a vertical Short, 2026-12-12.
//
// Evidence: in out/rax-dive-sunset-orbit.mp4 (38.9 s) the first body leaves the lip at 20.4 s. Before it:
// 6 s of the wrist radio, 4 s of the drop, two dare lines, and a 3.5 s orbit on the count. The first cut
// (prutti-jeffrey-dive.mp4, 20 s) jumped at 10 s; each cut since added a beat in front of the jump.
//
// The variation, three things:
//   1. Cold open ON the drop: fade up already in @prutti's eyes at the lip, looking straight down the forty
//      metres (the vertical frame is the cliff's shape; the hands at the bottom of it say "me"). No radio
//      opening; KPBJ still plays on @jeffrey's wrist for the bed.
//   2. He goes on "two". @prutti counts "three. two. one!" and @jeffrey leaves on "two" (1.0 s into the
//      clip), so "one!" is shouted at an empty ledge, and the eye follows him down. @prutti goes late,
//      on his own "LETS GOOOOO!". The wait for the jump is about 8 s instead of 20.
//   3. One lens story: 18 mm in the eye, a push to 84 on "i'm gonna do it.", back to 18 for the count.
// After the jumps it is dive-group's tail: a second in each screaming face, the drone down past the stairs,
// two splashes, the water, the card. Knobs at the top for the rehearsal.
import { CLIFF, DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';
import { clock } from '../clock.mjs';

// 🎛️ Rehearsal knobs.
const GO_AT = 1.0;          // seconds into "three. two. one!" that @jeffrey leaves (1.0 = on "two"; 2.0 = on "one"; 2.6 = after it)
const PRUTTI_AFTER = 0.35;  // seconds after the count ends that @prutti follows
const OPEN_DOWN = 1.2;      // seconds held looking down the drop before the first line
const SLOW = 0.5;           // the room's clock in the fall (1 = real time)

// Stand a stride back from the lip to build outward speed before takeoff (as dive-group).
const JEFFREY = [-1, CLIFF.lip - 0.95], EDGE = [1, JEFFREY[1]];
const EYE = { kind: 'eye', who: 'prutti', focalLength: 18, shake: 0.5, float: 1.1, turn: 9, within: false };
const JEFFREY_EYE = { ...EYE, who: 'jeffrey' };
const DRONE = { kind: 'follow', who: 'jeffrey', ahead: 1, back: -1, side: -4.5, up: 0, lookY: -0.55, focalLength: 26, within: false };
// The reverse angles look back along the divers' shared eyeline, just inside the other diver's reach.
const head = (who) => ({ kind: 'follow', who, back: -0.94, side: 0.14, up: -0.09, lookY: -0.13, focalLength: 48, within: false });

// 👀 One keeps their eyes on someone (aim eased after them) until `stop()`: `at` is how far under that one's eyes to look.
function watch(actor, who, at = 0) {
  let on = true;
  (async () => {
    while (on) {
      const me = actor.me, them = who.me;
      if (me && them) {
        const want = aim(me, { x: them.x, y: them.y - at, z: them.z });
        actor.control.yaw = (actor.control.yaw + turn(actor.control.yaw, want.yaw) * 0.2 + 360) % 360;
        actor.control.pitch += (Math.max(-85, Math.min(85, want.pitch)) - actor.control.pitch) * 0.2;
      }
      await clock.sleep(1000 / 30);
    }
  })();
  return () => { on = false; };
}
// 👁️ The eyes, eased over `seconds`, to a point [x, y, z] (y in the room's metres).
async function lookAt(actor, [x, y, z], seconds = 0.5) {
  const me = actor.me, want = aim(me, { x, y, z });
  const from = { yaw: actor.control.yaw, pitch: actor.control.pitch }, steps = Math.max(1, Math.round(seconds * 30));
  for (let i = 1; i <= steps; i++) {
    const k = i / steps, e = k < 0.5 ? 2 * k * k : 1 - (-2 * k + 2) ** 2 / 2;
    actor.control.yaw = (from.yaw + turn(from.yaw, want.yaw) * e + 360) % 360;
    actor.control.pitch = from.pitch + (Math.max(-85, Math.min(85, want.pitch)) - from.pitch) * e;
    await clock.sleep((seconds * 1000) / steps);
  }
}

export default {
  name: 'dive-on-two',
  size: [1080, 1920],
  fps: 60,
  captions: 'words',
  look: 'tape',
  hour: 16.8,
  tagScale: 3,
  room: DIVE_ROOM,
  handles: ['jeffrey', 'prutti'],
  voices: { jeffrey: 'jeffrey', prutti: 'prutti' },
  // (every line below is already made in voices/: nothing to generate for this rehearsal)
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
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: EDGE, facing: 0 });
    await camera.sees('prutti');
    jeffrey.control.pitch = -30;

    // Warm the water and spray before recording the fall (as dive-group: drawn once off the film).
    for (const [at, look] of [[[0, -36, 2], [0, -40, 12]], [[0, -38, 14], [0, -36, 0]], [[3, -39, 8], [-4, -40, 4]]]) {
      camera.shot({ kind: 'still', at, look, focalLength: 18, within: false });
      await wait(0.9);
    }

    // 0. Already at the lip, eyes straight down the drop: the water at the bottom of the frame, the hands at the bottom of us.
    prutti.control.yaw = 0;
    prutti.control.pitch = -78;
    camera.shot(EYE);
    fade(1, 0);
    await wait(0.6);
    await roll();
    fade(0, 0.6);
    await wait(OPEN_DOWN);
    const said = line(prutti, "bro. that's like forty meters.");
    await wait(1.5);
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, CLIFF.lip + 17], 0.6); // (a little out: the far water)
    await said;

    // 1. Up to him. The dare, and his answer close.
    const followJeffrey = watch(prutti, jeffrey);
    const followPrutti = watch(jeffrey, prutti);
    try {
      await wait(0.5);
      await line(prutti, "you're not gonna do it.");
      tags(false);
      camera.shot({ ...EYE, focalLengthTo: 84, seconds: 0.85 });
      await line(jeffrey, "i'm gonna do it.");
      await wait(0.2);
      camera.shot({ ...EYE, focalLength: 84, focalLengthTo: 18, seconds: 0.45 });

      // 2. The count. He leaves on "two", and the world slows as he goes (the count keeps the voice's own time:
      // sound.mjs plays lines in real time, the radio and the screams on the room's clock); the eye follows him
      // off the lip and "one!" is said to an empty ledge.
      const count = line(prutti, 'three. two. one!');
      await wait(GO_AT);
      jeffrey.control.right = 1; // (facing @prutti, his right is north: out over the edge)
      await wait(0.075);
      jeffrey.jump();
      const slowing = ramp(SLOW, 0.3);
      await wait(0.45);
      jeffrey.control.right = 0;
      await slowing;
      await count;
      await wait(PRUTTI_AFTER);

      // 3. @prutti goes after him: eyes off him and up, square to the edge, a run at it, yelling.
      followJeffrey();
      await lookAt(prutti, [EDGE[0], prutti.me.y - 2, CLIFF.lip + 6], 0.25);
      prutti.control.fwd = 1;
      for (let i = 0; i < 120 && prutti.me.z < CLIFF.lip - 0.35; i++) await wait(1 / 60);
      prutti.jump();
      const shout = line(prutti, 'LETS GOOOOO!');
      await wait(0.4);
      prutti.control.fwd = 0.2;
      await wait(0.3);
      camera.shot(JEFFREY_EYE); // (from his head: us coming down after him)
      await wait(0.6);
      camera.shot(DRONE);
      await shout;
      prutti.control.fwd = 0;

      // 4. Let the shouted line finish before the two fall screams open their mouths.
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
      for (let i = 0; i < 600 && wet.size < divers.length; i++) {
        for (const diver of divers) {
          if (!diver.me?.swimming || wet.has(diver)) continue;
          wet.add(diver);
          diver.control.right = 0;
          diver.control.fwd = 0;
          cue('splash', diver);
          diver.tuck(true);
        }
        await wait(1 / 60);
      }
      if (wet.size !== divers.length) throw Error('Both divers must reach the water');
      // Stay with both bodies as their momentum takes them below the waterline.
      camera.shot({ ...DRONE, up: -0.65, lookY: -0.35, side: -3.6 });
      await wait(2.15);
      for (const diver of divers) diver.tuck(false);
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
