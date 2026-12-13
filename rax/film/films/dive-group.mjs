// @prutti counts them in. Both eyes and a drone cover the jump; each face gets a second in the fall.
import { CLIFF, DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';
import { clock } from '../clock.mjs'; // (the film's clock: wall time on a screen, the take's own offline)

// Stand a stride back from the lip to build outward speed before takeoff.
const JEFFREY = [-1, CLIFF.lip - 0.95], EDGE = [1, JEFFREY[1]], START = [9.2, -10.3];
const EYE = { kind: 'eye', who: 'prutti', aperture: 4, focusOn: 'jeffrey', focalLength: 18, shake: 0.5, float: 1.1, turn: 9, within: false };

const JEFFREY_EYE = { ...EYE, who: 'jeffrey', focusOn: 'prutti' };
const DRONE = { kind: 'follow', who: 'jeffrey', ahead: 1, back: -1, side: -4.5, up: 0, lookY: -0.55, aperture: 3.5, focusOn: 'jeffrey', focalLength: 26, within: false };

// The reverse angles look back along the divers’ shared eyeline, just inside the other diver’s reach.
const head = (who) => ({ kind: 'follow', who, back: -0.94, side: 0.14, up: -0.09, lookY: -0.13, aperture: 1.8, focusOn: who, focalLength: 48, within: false });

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
  captions: 'words',
  look: 'tape',
  titleMark: { word: 'RAX', suffix: '.ac', revealSeconds: .18, centerY: .25, shade: .16 },
  hour: 16.8,
  tagScale: 3,
  room: DIVE_ROOM,
  handles: ['jeffrey', 'prutti'],
  voices: { jeffrey: 'jeffrey', prutti: 'prutti' },
  lines: [
    ['prutti', 'Hey, Jeffrey!'], ['jeffrey', 'Hey!'], ['prutti', 'Hahaha!'], ['jeffrey', 'Ha ha ha!'],
    ['prutti', "bro. that's like forty meters."],
    ['prutti', "you're not gonna do it."],
    ['jeffrey', "i'm gonna do it."],
    ['prutti', 'three. two. one!'],
    ['prutti', 'LETS GOOOOO!', { scream: true }],
  ],
  radio: { who: 'prutti', station: 'kpbj' },
  colors: {
    prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })),
  },
  async direct({ cast, camera, wristOpen, wristTap, mark, line, cue, ramp, wait, roll, fade, tags, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.15, wind: 3 });
    await camera.cut(DIVE_ROOM);
    const jeffrey = await cast('jeffrey', { room: DIVE_ROOM, at: JEFFREY, facing: 0 });
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: START, facing: 84 });
    await camera.sees('prutti');
    jeffrey.control.pitch = -30;

    // Warm the water and spray before recording the fall.
    for (const [at, look] of [[[0, -36, 2], [0, -40, 12]], [[0, -38, 14], [0, -36, 0]], [[3, -39, 8], [-4, -40, 4]]]) {
      camera.shot({ kind: 'still', at, look, focalLength: 18, within: false });
      await wait(0.9);
    }

    const wristShot = { ...EYE, aperture: 5.6, focusDistance: .44 };
    await lookAt(prutti, [64, 2.5, 0], 0.35);
    tags(false);
    wristOpen(prutti);
    camera.shot(wristShot);
    camera.open(0);
    await wait(1.1);
    await roll();
    await wait(.65);
    const approach = prutti.walkTo(EDGE[0], EDGE[1] - .42, { pace: .46, within: .12, turnFirst: .75 });
    const tuning = async () => {
      await wristTap(prutti, 'radio', .55);
      await wait(.18);
      await wristTap(prutti, 'tune:kpbj', .49);
      await wristTap(prutti, 'volume-up', .35);
      await wristTap(prutti, 'volume-up', .21);
      await wristTap(prutti, 'volume-up', .20);
      await wait(.18);
      wristOpen(prutti, false);
      camera.shot({ ...wristShot, focusDistanceTo: 4, seconds: .65 });
    };
    const greeting = async () => {
      await wait(2.63);
      await line(prutti, 'Hey, Jeffrey!', 'Hey, @jeffrey!');
      await line(jeffrey, 'Hey!');
    };
    await Promise.all([approach, tuning(), greeting()]);
    tags(true, 3);
    camera.shot(EYE);
    await lookAt(prutti, [jeffrey.me.x, jeffrey.me.y, jeffrey.me.z], .36);
    camera.shot({ ...EYE, focusDistance: 4, focusDistanceTo: 40, seconds: .7 });
    await prutti.walkTo(EDGE[0], CLIFF.lip - .12, { pace: .68, within: .06, turnFirst: .18 });
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, CLIFF.lip + 17], 0.7);
    const waterLens = { ...EYE, focusDistance: Math.hypot(prutti.me.y-DIVE_WATER.level, 17), aperture: 4 };
    camera.shot({ ...waterLens, focalLength: 18, focalLengthTo: 66, seconds: .70 });
    await wait(.88);
    camera.shot({ ...waterLens, focalLength: 66, focalLengthTo: 18, seconds: .46 });
    await line(prutti, "bro. that's like forty meters.");
    // Back off the lip without turning our back on the drop.
    prutti.control.fwd = -0.22;
    for (let i = 0; i < 100 && prutti.me.z > EDGE[1] + 0.06; i++) await wait(1 / 60);
    prutti.control.fwd = 0;
    let followJeffrey = watch(prutti, jeffrey);
    let followPrutti = watch(jeffrey, prutti);
    try {
      camera.shot(EYE);
      await wait(0.9);
      await line(prutti, "you're not gonna do it.");
      tags(false);
      camera.shot({ ...EYE, aperture: 1.8, focalLengthTo: 84, seconds: 0.85 });
      await line(jeffrey, "i'm gonna do it.");
      await wait(0.20);
      camera.shot({ ...EYE, aperture: 1.8, apertureTo: 4, focalLength: 84, focalLengthTo: 18, seconds: 0.45 });
      const divers = [jeffrey, prutti];
      followJeffrey(); followPrutti();
      camera.shot({ kind: 'still', at: [4.1,2.45,-.85], look: [0,.9,-6.0], focalLength: 22, aperture: 5.6, within: false });
      await Promise.all(divers.map(d => d.walkTo(d.me.x, -7.55, { pace: .72, within: .12 })));
      await Promise.all(divers.map(d => lookAt(d, [d.me.x, d.me.y-.38, CLIFF.lip+1], .62)));
      await ramp(.46,.16);
      const count = line(prutti, 'three. two. one!');
      await wait(1.9);
      for (const d of divers) d.control.fwd = 1;
      async function until(test, label, timeout = 3000) {
        const start = clock.now(); // (the film's clock: offline, a frame takes longer than wall time allows)
        while (!test()) { if (clock.now()-start > timeout) throw Error(label + ' ' + JSON.stringify(divers.map(d => [d.body().z,d.body().vz,d.body().footTrick,d.body().footFrames]))); await wait(.009); }
      }
      await until(() => divers.every(d => d.body().vz >= 8.7 && d.body().z > -6.7), 'run-up');
      for (const d of divers) d.tuck(true);
      await until(() => divers.every(d => d.body().footTrick === 'slide'), 'slide');
      for (const d of divers) cue('slide',d);
      await until(() => Math.max(...divers.map(d => d.body().z)) >= CLIFF.lip-.78, 'slide to lip');
      for (const d of divers) d.jump();
      camera.shot(JEFFREY_EYE);
      const shout = count.then(() => line(prutti, 'LETS GOOOOO!'));
      await ramp(.30,.16);
      await wait(.27);
      camera.shot(EYE);
      await until(() => divers.every(d => /flip/.test(d.body().footTrick) && d.body().footFrames >= 9), 'tuck');
      camera.shot({ kind: 'still', at: [5,2.5,.8], look: [0,2,-3.5], aperture: 4, focalLength: 27, within: false });
      for (const d of divers) { d.control.fwd=0; d.tuck(false); }
      await until(() => divers.every(d => d.body().flipOpen), 'layout');
      followJeffrey = watch(prutti, jeffrey); followPrutti = watch(jeffrey, prutti);
      await until(() => divers.every(d => d.body().footFrames >= d.body().flipTicks), 'finish layout');
      await wait(.16);
      await shout;

      // Let the shouted line finish before the two fall screams open their mouths.
      for (const diver of divers) cue('scream', diver);
      await ramp(0.05, 0.25);
      camera.shot(head('prutti'));
      await wait(1);
      camera.shot(head('jeffrey'));
      await wait(1);

      camera.shot(DRONE);
      for (const diver of divers) diver.control.rag = true;
      await ramp(.72,.3);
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
      if (wet.size !== divers.length) throw Error('Both divers must reach the water ' + JSON.stringify(divers.map(d => [d.body().x,d.body().y,d.body().z,d.body().vy,d.body().onGround,d.body().swimming,d.body().alive])));
      // Stay with both bodies as their momentum takes them below the waterline.
      camera.shot({ ...DRONE, up: -0.3, lookY: -0.95, side: -3.6 });
      await wait(.65);
      for (const diver of divers) diver.control.rag = false;
      await ramp(1,.2);
      await wait(2.60);
      for (const diver of divers) diver.tuck(false);
      // First-person during the ascent: the wet watch breaks the surface with its wearer.
      for (let i = 0; i < 240 && prutti.me.y < DIVE_WATER.level - 3; i++) await wait(1 / 60);
      camera.shot({ ...wristShot, focusDistance: 2, focusDistanceTo: .44, seconds: .52 });
      wristOpen(prutti);
      for (let i = 0; i < 240 && divers.some(d => d.me.y < DIVE_WATER.level + .12); i++) await wait(1 / 60);
      for (const diver of divers) cue('breath', diver);
      await wait(.60);
      const switchOff = async () => {
        await wristTap(prutti, 'tune:kpbj', .48);
        await wait(.12);
        wristOpen(prutti, false);
        await wait(.22);
        followPrutti(); followJeffrey();
        const center = [(prutti.me.x+jeffrey.me.x)/2, DIVE_WATER.level+.12, (prutti.me.z+jeffrey.me.z)/2];
        camera.shot({ kind:'orbit', around:center, look:center, radius:4, radiusTo:5.4, above:2, aboveTo:11,
          phase:90, sweep:148, seconds:4.4, focalLength:26, focalLengthTo:21, aperture:6, within:false });
        for (let n=0; n<53; n++) {
          for (const d of divers) { d.control.pitch = 0; d.control.yaw = (72+n*4.9)%360; d.control.fwd = .62; }
          await wait(.083);
        }
        for (const d of divers) d.control.fwd = 0;
      };
      const laugh = async () => {
        await wait(.84);
        await Promise.all([line(prutti, 'Hahaha!', null), wait(.25).then(() => line(jeffrey, 'Ha ha ha!', null))]);
      };
      const title = async () => {
        await wait(1.38);
        cue('rax-theme');
        await mark('', 3.7);
      };
      await Promise.all([switchOff(), laugh(), title()]);
      await fade(1, 0.8);
    } finally {
      followJeffrey();
      followPrutti();
    }
  },
};
