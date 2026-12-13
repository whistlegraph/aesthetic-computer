// 👁️ "dive-group": the dive all together, out of @prutti's eyes (2026-12-11, @jeffrey: "can we do a group jump now … and i wanna hear jump
// sounds"). The sequel to dive-pov, one take held in his head: @jeffrey and nova stand at the lip looking down the forty metres; he walks up
// and makes three, asks who's ready, nova says no, @jeffrey talks himself into it, and on his count all three go at once. Out over the edge
// together, @jeffrey throwing a backflip beside us and nova straight as a pin, the world slowing at the top of it, our eyes on him and then
// on the water coming up, three screams and three splashes, and yelling in the water after. Every jump is heard (shoot.mjs logs a cue for
// each and sound.mjs makes a "hup" from the mouth and the push off from the feet). The radio is on @jeffrey's wrist (KPBJ).
import { DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';
import { clock } from '../clock.mjs'; // (the film's clock: wall time on a screen, the take's own offline)

const LIP = -4;
// Nova and @jeffrey a metre apart at the edge, facing out over it (north, +z: a body's right is -x). @prutti comes up on @jeffrey's left.
const NOVA = [-0.9, LIP - 0.2], JEFFREY = [0.1, LIP - 0.2], START = [1.7, -7.6], EDGE = [1.05, LIP - 0.25];
const EYE = { kind: 'eye', who: 'prutti', focalLength: 18, shake: 0.5, float: 1.1, turn: 9, within: false };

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
  name: 'dive-group',
  size: [1080, 1920],
  fps: 60,
  hour: 16.8,
  tagScale: 6,
  room: DIVE_ROOM,
  handles: ['jeffrey', 'prutti', 'nova'],
  // 🗣️ @jeffrey in his own voice, @prutti in his (Pruttivox), nova a stock one: voices.mjs makes the lines before a shoot.
  voices: { jeffrey: 'jeffrey', prutti: 'prutti', nova: 'female:2' },
  lines: [
    ['prutti', 'everybody ready?'],
    ['nova', 'no.'],
    ['jeffrey', 'ok. ok ok ok.'],
    ['prutti', 'three. two. one!'],
    ['prutti', 'LETS GOOOOO!', { scream: true }],
    ['nova', 'first try!!', { scream: true }],
  ],
  radio: { who: 'jeffrey', station: 'kpbj' },
  // 🎨 @prutti in gold (his own arms are in the picture), nova in a pink of her own: neither is @jeffrey's blue.
  colors: {
    prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })),
    nova: [[255, 196, 226], [255, 150, 205], [244, 104, 182], [222, 66, 160], [190, 44, 140]].map(([r, g, b]) => ({ r, g, b })),
  },
  async direct({ cast, camera, card, mark, line, cue, ramp, wait, roll, fade, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.15, wind: 3 });
    await camera.cut(DIVE_ROOM);
    const jeffrey = await cast('jeffrey', { room: DIVE_ROOM, at: JEFFREY, facing: 0 });
    const nova = await cast('nova', { room: DIVE_ROOM, at: NOVA, facing: 0 });
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: START, facing: 0 });
    await camera.sees('prutti');
    const until = async (test, seconds) => { for (let i = 0; i < seconds * 120 && !test(); i++) await wait(1 / 120); };
    jeffrey.control.pitch = -30;
    nova.control.pitch = -35;

    // 0. Before the roll, the page goes down the drop once and looks round the water (the basin, the water and its spray drawn for the first time
    // stalled the page for 1.8 s mid-fall in the first take; drawn once here, off the film, they are ready when the three of us come down).
    for (const [at, look] of [[[0, -36, 2], [0, -40, 12]], [[0, -38, 14], [0, -36, 0]], [[3, -39, 8], [-4, -40, 4]]]) {
      camera.shot({ kind: 'still', at, look, focalLength: 18, within: false });
      await wait(0.9);
    }

    // 1. In his eyes, back on the ledge: the two of them small at the lip, looking down. Up to the edge beside @jeffrey.
    prutti.control.yaw = aim(prutti.me, { x: EDGE[0], y: prutti.me.y, z: EDGE[1] }).yaw;
    camera.shot(EYE);
    fade(1, 0);
    await wait(0.4);
    await roll();
    fade(0, 0.8);
    await prutti.walkTo(EDGE[0], EDGE[1], { pace: 0.3, within: 0.08, turnFirst: 0.2 });
    await prutti.face([EDGE[0], EDGE[1] + 6], 0.3);

    // 2. Down the drop, then along the row: who's ready?
    await lookAt(prutti, [EDGE[0] - 0.3, DIVE_WATER.level, EDGE[1] + 9], 0.9);
    await wait(0.5);
    const row = watch(prutti, nova, 0.1); // (along the row to nova, past @jeffrey's shoulder)
    jeffrey.control.pitch = 0;
    await line(prutti, 'everybody ready?');
    await nova.face([prutti.me.x, prutti.me.z], 0.5);
    await line(nova, 'no.');
    row();
    const him = watch(prutti, jeffrey, 0.05);
    await jeffrey.face([prutti.me.x, prutti.me.z], 0.5);
    await line(jeffrey, 'ok. ok ok ok.');
    await Promise.all([jeffrey.face([JEFFREY[0], JEFFREY[1] + 6], 0.5), nova.face([NOVA[0], NOVA[1] + 6], 0.5)]);
    him();
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, EDGE[1] + 14], 0.4);
    await line(prutti, 'three. two. one!');

    // 3. All three at once: out over the edge (every jump heard), and the world slows at the top of it (ramp: the room's own clock).
    for (const a of [jeffrey, nova, prutti]) { a.control.yaw = 0; a.control.fwd = 1; }
    nova.jump(); jeffrey.jump(); prutti.jump();
    const slowing = ramp(0.35, 0.4);
    const eyes = watch(prutti, jeffrey, 0.1); // (our eyes on him, beside and below us)
    await until(() => (jeffrey.me?.y ?? 0) >= 2.6, 2);
    jeffrey.tuck(true); // (a backflip, beside us: footwork.mjs, as dive-pov throws one)
    jeffrey.control.fwd = -0.3;
    await until(() => jeffrey.me?.footTrick === 'backflip', 2);
    jeffrey.control.fwd = 0.2;
    await until(() => (jeffrey.me?.footFrames ?? 0) >= (jeffrey.me?.flipTicks ?? 40) - 3, 5);
    jeffrey.tuck(false);
    for (const a of [nova, prutti]) a.control.fwd = 0.2;
    await slowing;
    await wait(0.4);
    await ramp(1, 0.35);
    for (const a of [jeffrey, nova, prutti]) cue('scream', a); // 😱 three of them, ours in our own head
    eyes();
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, prutti.me.z + 3], 0.8); // (then down: the water coming up)

    // 4. Three splashes, each as that body goes in.
    const wet = new Set();
    for (let i = 0; i < 600 && wet.size < 3; i++) {
      for (const a of [jeffrey, nova, prutti]) if (!wet.has(a) && a.me?.swimming) { wet.add(a); a.control.fwd = 0; cue('splash', a); }
      await wait(1 / 60);
    }
    await wait(0.6);

    // 5. In the water: look round at the two of them, and yell.
    prutti.control.pitch = 0;
    const after = watch(prutti, jeffrey, 0);
    await wait(0.6);
    const lets = line(prutti, 'LETS GOOOOO!');
    await wait(1.4);
    await lets;
    await line(nova, 'first try!!');
    after();
    await card('dive', '', 1.5);
    await mark('', 3.2);
    await fade(1, 0.8);
  },
};
