// 👁️ "dive-pov": the dive seen out of @prutti's own eyes, as rax shows a body to itself (2026-12-11, @jeffrey: "can prutti be from first
// person … so we see him like going up to jeffrey … tapping on shoulder … and more in the scene … and maybe we don't have the other
// character"). One take, no cuts, held in his head: he walks up the ledge to @jeffrey, who stands at the lip looking out, taps him on the
// shoulder, steps back as he turns round, has it out with him, goes to the edge beside him and looks down the forty metres, counts him in,
// and watches him go: the flips, the fall, the water, from the top. His hands are in the picture the whole way, as they are in the game;
// the radio is on @jeffrey's wrist now (KPBJ), so it goes down the cliff with him.
import { DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';

const LIP = -4;
// @jeffrey at the very edge, facing out over it (north, +z: his right is -x). @prutti starts well back on the ledge.
const JEFFREY = [0.1, -4.15], START = [0.9, -7.6];
// 🤚 Where @prutti stands to tap @jeffrey's right shoulder: 0.35 m behind him and 0.15 m to his right, as emotes.mjs `tap` reaches (a body seen
// through its own eyes is set back 0.2 m from them, so its arm reaches less far ahead of the eye than it would of a body seen whole).
const TAP = [JEFFREY[0] - 0.15, JEFFREY[1] - 0.35];
// Beside him at the lip, on his left, a quarter metre back from it.
const EDGE = [JEFFREY[0] + 0.7, LIP - 0.25];
// The eye, all the way: a 18 mm lens (a head's own wide view), steadier than a hand but bobbing with each step (camera.mjs `eye`).
const EYE = { kind: 'eye', who: 'prutti', focalLength: 18, shake: 0.5, float: 1.1, turn: 9, within: false };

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
  name: 'dive-pov',
  size: [1080, 1920],
  fps: 60,
  hour: 16.8,
  tagScale: 6,
  room: DIVE_ROOM,
  handles: ['jeffrey', 'prutti'],
  // 🗣️ @jeffrey in his own voice, @prutti in his (Pruttivox): voices.mjs makes the lines before a shoot.
  voices: { jeffrey: 'jeffrey', prutti: 'prutti' },
  lines: [
    ['prutti', "you're not gonna do it."],
    ['jeffrey', "i'm gonna do it."],
    ['prutti', "bro. that's like forty meters."],
    ['jeffrey', 'ok. ok ok ok.'],
    ['prutti', 'send it!', { scream: true }],
    ['prutti', 'three. two. one!'],
    ['prutti', 'LETS GOOOOO!', { scream: true }],
    ['prutti', 'first try!!', { scream: true }],
  ],
  radio: { who: 'jeffrey', station: 'kpbj' },
  // 🎨 @prutti in gold, top to bottom into a warm orange, so his own arms in the picture are not taken for @jeffrey's blue (a seat's own colour was blue too).
  colors: { prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })) },
  async direct({ cast, camera, card, mark, line, cue, ramp, wait, roll, fade, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.15, wind: 3 });
    await camera.cut(DIVE_ROOM);
    const jeffrey = await cast('jeffrey', { room: DIVE_ROOM, at: JEFFREY, facing: 0 });
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: START, facing: 0 });
    await camera.sees('prutti');
    const until = async (test, seconds) => { for (let i = 0; i < seconds * 120 && !test(); i++) await wait(1 / 120); };
    const apart = () => Math.hypot(prutti.me.x - jeffrey.me.x, prutti.me.z - jeffrey.me.z);

    // 1. In his eyes, back on the ledge: @jeffrey small at the lip, his back to us, the drop and the sky past him. Up the ledge to him.
    prutti.control.yaw = aim(prutti.me, { x: JEFFREY[0], y: prutti.me.y, z: JEFFREY[1] }).yaw;
    camera.shot(EYE);
    fade(1, 0);
    await wait(0.4);
    await roll();
    fade(0, 0.8);
    await prutti.walkTo(TAP[0], TAP[1], { pace: 0.22, within: 0.05, turnFirst: 0.2 }); // (an easy walk: 0.42 read as a run)

    // 2. The tap: square behind him, eyes on his right shoulder, the hand out to it twice.
    await prutti.face([TAP[0], TAP[1] + 5], 0.3);
    await lookAt(prutti, [JEFFREY[0] - 0.27, jeffrey.me.y - 0.35, JEFFREY[1]], 0.35);
    prutti.emote('tap', 1.3);
    await wait(0.9);
    // He looks round over that shoulder, then turns round to face us, and we step back off him.
    await jeffrey.face([prutti.me.x, prutti.me.z], 0.9);
    const backing = (async () => { prutti.control.fwd = -0.35; await until(() => apart() >= 0.95, 3); prutti.control.fwd = 0; })();
    const eyes = watch(prutti, jeffrey, 0.05);
    await backing;
    await wait(0.15);

    // 3. Face to face.
    prutti.emote('point', 1.7); // (at him, along our eyes)
    await line(prutti, "you're not gonna do it.");
    await wait(0.15);
    await line(jeffrey, "i'm gonna do it.");

    // 4. He turns back to the drop and looks over; we go to the edge beside him and look down it with him.
    eyes();
    const over = jeffrey.face([JEFFREY[0], JEFFREY[1] + 6], 0.7).then(() => { jeffrey.control.pitch = -45; });
    await prutti.walkTo(EDGE[0], EDGE[1], { pace: 0.4, within: 0.08, turnFirst: 0.3 });
    await over;
    await lookAt(prutti, [EDGE[0], DIVE_WATER.level, EDGE[1] + 9], 0.9);
    prutti.emote('point', 1.8); // (down it)
    await line(prutti, "bro. that's like forty meters.");
    await wait(0.2);

    // 5. Back to him. He looks up and round at us, and talks himself into it.
    const beside = watch(prutti, jeffrey, 0.05);
    jeffrey.control.pitch = 0;
    await jeffrey.face([prutti.me.x, prutti.me.z], 0.6);
    await line(jeffrey, 'ok. ok ok ok.');
    await line(prutti, 'send it!'); // (no emote: a clap or a cheer is under or over the picture out of these eyes; the hands stay up in it)
    await jeffrey.face([JEFFREY[0], JEFFREY[1] + 6], 0.5);
    await line(prutti, 'three. two. one!');

    // 6. He goes, and the world slows (ramp: the room's own clock): a double gainer that opens into a layout with a full twist (footwork.mjs,
    // thrown as in dive.mjs), and our eyes go after him, over the edge and all the way down.
    jeffrey.control.yaw = 0;
    jeffrey.control.fwd = 1;
    jeffrey.jump();
    const slowing = ramp(0.3, 0.45);
    await until(() => (jeffrey.me?.y ?? 0) >= 2.8, 2);
    jeffrey.tuck(true);
    jeffrey.control.fwd = -0.3;
    await until(() => jeffrey.me?.footTrick === 'backflip', 2);
    jeffrey.control.fwd = 0.2;
    const first = jeffrey.me?.footStartSeq;
    await until(() => (jeffrey.me?.footFrames ?? 0) >= 24, 5);
    jeffrey.control.fwd = -0.3;
    await until(() => jeffrey.me?.footStartSeq !== first || (jeffrey.me?.footFrames ?? 0) >= 40, 3);
    jeffrey.control.fwd = 0.2;
    await until(() => jeffrey.me?.footStartSeq !== first && (jeffrey.me?.footFrames ?? 0) >= 15, 4);
    jeffrey.tuck(false);
    jeffrey.control.right = 0.6;
    await until(() => !!jeffrey.me?.flipOpen, 1);
    jeffrey.control.right = 0;
    await until(() => (jeffrey.me?.footFrames ?? 0) >= (jeffrey.me?.flipTicks ?? 0) - 3, 5);
    await slowing;
    await ramp(1, 0.35);
    cue('scream', jeffrey); // 😱 from his mouth, falling away from us
    for (let i = 0; i < 360 && !jeffrey.me?.swimming; i++) await wait(1 / 60);
    jeffrey.control.fwd = 0;
    cue('splash', jeffrey);
    await wait(0.5);

    // 7. From the top: yelling down at him in the water, pointing.
    prutti.emote('point', 3);
    const lets = line(prutti, 'LETS GOOOOO!');
    await wait(1.6);
    await lets;
    await line(prutti, 'first try!!');
    beside();
    await card('dive', '', 1.5);
    await mark('', 3.2);
    await fade(1, 0.8);
  },
};
