// 🤿 "dive": a crew at the cliff (dive.mjs), shot like the best part of a
// skate video: one drone and a fast lens that never cuts. It opens out over
// the drop on jeffrey's face, soft until the autofocus finds him, racks back to
// nova on the ledge behind him and forward again as he answers, looks down
// the forty metres in a dolly zoom, turns with him for the run-up, follows
// him off the edge, through the flip and into the water, and climbs the face
// back up to the crew yelling down at him; on the way down it cuts into his
// eyes for the fall screen (crosshair, scream, the white of the hit). Every
// word is spoken (voices.mjs)
// and the only music is the radio on prutti's wrist (KPBJ), live as the take is shot
// (sound.mjs hears it from where he stands, so it falls away with the fall
// and comes back with the climb). @jeffrey's first crew video (2026-12-08);
// voices, focus pulls and the radio 2026-12-10.
import { DIVE_ROOM, DIVE_WATER } from '../../dive.mjs';
import { aim, turn } from '../camera.mjs';

const LIP = -4;
// Jeffrey at the very edge, facing out over it. Nova back on the ledge behind
// him, far enough off the drone's line to him (0.8 m, to the right of his
// head) that the rack has her to land on. Prutti off to the side, the radio on
// his wrist.
const JEFFREY = [0.1, -4.15], NOVA = [0.55, -7.3], PRUTTI = [2.2, -6.0];
// The drone hangs out over the drop, under two metres off jeffrey's face, looking back at the ledge.
const HOVER = [0.3, 1.72, -2.4];
const close = { kind: 'still', at: HOVER, look: 'jeffrey', focalLength: 50, aperture: 1.4 };
// Straight up behind jeffrey's head, steep (68°), so the line on past him clears the lip and goes down the drop.
const behind = (d) => [JEFFREY[0], 1.6 + 0.927 * d, JEFFREY[1] - 0.375 * d];
// 👀 One of the crew keeps their eyes on someone (their head and aim turn after them, eased) until `stop()`.
function watch(actor, who) {
  const timer = setInterval(() => {
    const me = actor.me, them = who.me;
    if (!me || !them) return;
    const want = aim(me, them);
    actor.control.yaw = (actor.control.yaw + turn(actor.control.yaw, want.yaw) * 0.25 + 360) % 360;
    actor.control.pitch += (Math.max(-85, Math.min(85, want.pitch)) - actor.control.pitch) * 0.25;
  }, 1000 / 30);
  return () => clearInterval(timer);
}

export default {
  name: 'dive',
  size: [1280, 720],
  fps: 60,
  hour: 16.8,
  tagScale: 6, // (names over heads six HUD pixels to each of theirs, as big as the subtitles: readable on a phone)
  // 📹 Handycam: every shot held by hand, a little jitter and more of a slow sway and roll (camera.mjs shake, float).
  hand: { shake: 1.4, float: 2.5 }, // late afternoon: low sun across the ledge and down the face
  room: DIVE_ROOM,
  handles: ['jeffrey', 'nova', 'prutti'],
  // 🗣️ Through AC's say (voices.mjs makes the lines before a shoot): @jeffrey dives in his own voice and @prutti hypes him in his
  // (Pruttivox); nova has an ElevenLabs stock one (2026-12-11, @jeffrey: "can do jeffrey and prutti's eleven labs voices now?",
  // "can the characters be @jeffrey and @prutti"; they were kip and rue).
  voices: { jeffrey: 'jeffrey', nova: 'female:2', prutti: 'prutti' },
  lines: [
    ['nova', "you're not gonna do it."],
    ['jeffrey', "i'm gonna do it."],
    ['prutti', "bro. that's like forty meters."],
    ['jeffrey', 'ok. ok ok ok.'],
    ['prutti', 'send it!', { scream: true }],
    ['nova', 'three. two. one!'],
    ['prutti', 'LETS GOOOOO!', { scream: true }],
    ['nova', 'first try!!', { scream: true }],
  ],
  // 📻 Prutti's wrist is tuned to KPBJ (one of the wrist's stations), recorded live off it as the take is shot.
  radio: { who: 'prutti', station: 'kpbj' },
  async direct({ cast, camera, card, mark, tags, line, cue, hud, flash, unseen, ramp, wait, roll, fade, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.15, wind: 3 }); // (a clear evening, whatever Los Angeles is doing)
    await camera.cut(DIVE_ROOM);
    const jeffrey = await cast('jeffrey', { room: DIVE_ROOM, at: JEFFREY, facing: 0 });
    const nova = await cast('nova', { room: DIVE_ROOM, at: NOVA, facing: 10 });
    const prutti = await cast('prutti', { room: DIVE_ROOM, at: PRUTTI, facing: 320 });
    await camera.sees('prutti');
    const aside = () => {}; // (a walk that stops short is no matter)

    // 1. Out over the drop on jeffrey's face, 65 mm wide open: it opens soft and the autofocus hunts for him.
    camera.shot({ ...close, autofocus: { from: 0.35, hunt: 0.9, lag: 0.25 } });
    fade(1, 0);
    await wait(0.6);
    await roll();
    fade(0, 0.9);
    await wait(1.7);
    // 2. Nova, back on the ledge behind him: the focus goes to her as she speaks, and back to him as he answers.
    camera.shot({ ...close, focusOn: 'jeffrey', focusOnTo: 'nova', seconds: 0.7, ease: 'inOut' }, { cut: false });
    const doubt = watch(nova, jeffrey);
    nova.emote('point', 1.8); // 🙋 (emotes.mjs: along her eyes, at him)
    await line(nova, "you're not gonna do it.");
    doubt();
    camera.shot({ ...close, focusOn: 'nova', focusOnTo: 'jeffrey', seconds: 0.5, ease: 'inOut' }, { cut: false });
    await wait(0.25);
    await line(jeffrey, "i'm gonna do it.");

    // 3. He looks over. The drone rises behind him for a dolly zoom down the drop: far and long (90 mm),
    // coming in close and wide (25 mm), so he holds his size and the water falls away under him.
    jeffrey.control.pitch = -45;
    camera.shot({ kind: 'move', from: behind(3.6), to: behind(1.0), look: 'jeffrey', lookY: -0.9, focalLength: 90, focalLengthTo: 25, aperture: 2.8, seconds: 3.4, ease: 'inOut' });
    await wait(0.6);
    await line(prutti, "bro. that's like forty meters.");
    await wait(0.5);

    // 4. He looks up from it. The drone swings out in front of him, low over the drop, the ledge and sky
    // behind him: he talks himself into it, and prutti yells from off to the side.
    jeffrey.control.pitch = 0;
    camera.shot({ kind: 'follow', who: 'jeffrey', back: -1.25, up: -0.4, side: 0.45, focalLength: 35, aperture: 1.4, smooth: 3, within: false });
    await wait(0.5);
    await line(jeffrey, 'ok. ok ok ok.');
    await wait(0.2);
    prutti.emote('cheer', 1.6);
    await line(prutti, 'send it!');
    // 5. Round behind him for the count, the drop ahead.
    camera.shot({ kind: 'follow', who: 'jeffrey', back: 1.5, up: 0.35, side: 0.6, focalLength: 28, aperture: 2, smooth: 3 });
    await wait(0.5);
    nova.emote('clap', 2.2);
    await line(nova, 'three. two. one!');

    // 6. He goes, and the world slows (ramp: the room's own clock, so every body and the radio slow with it):
    // a bullet-time arc round him, in front, from his right to his left, through a double gainer (two
    // backflips thrown while still going forward) that opens, halfway round the second, into a layout with a
    // full twist (footwork.mjs). Back to real time for the drop, into his eyes, and the water.
    // (The direction only counts on the tick a flip is thrown, so a light tap back throws each backflip and
    // 0.2 forward, under the .25 that would throw one, keeps him going out over the water.)
    const until = async (test, seconds) => { for (let i = 0; i < seconds * 120 && !test(); i++) await wait(1 / 120); };
    camera.shot({ kind: 'orbit', around: 'jeffrey', radius: 3.4, above: -0.5, lookY: -0.7, phase: 75, sweep: -150, seconds: 4.8, ease: 'inOut', focalLength: 24, aperture: 2, within: false });
    jeffrey.control.yaw = 0;
    jeffrey.control.fwd = 1;
    jeffrey.jump();
    const slowing = ramp(0.3, 0.45);
    // The crew run to the edge to watch him go.
    // The crew run to the edge to watch him go, and from there their eyes follow him all the way down.
    const eyes = [];
    // (Right up to the edge, a quarter metre back from it: so from the water forty metres down they show from the chest up over it.)
    nova.walkTo(-0.9, LIP - 0.15, { pace: 0.8, turnFirst: 0.2, within: 0.12 }).then(() => eyes.push(watch(nova, jeffrey)), aside);
    prutti.walkTo(1.0, LIP - 0.15, { pace: 0.8, turnFirst: 0.2, within: 0.12 }).then(() => eyes.push(watch(prutti, jeffrey)), aside);
    await until(() => (jeffrey.me?.y ?? 0) >= 2.8, 2);
    jeffrey.tuck(true);
    jeffrey.control.fwd = -0.3; // (the first backflip)
    await until(() => jeffrey.me?.footTrick === 'backflip', 2);
    jeffrey.control.fwd = 0.2;
    const first = jeffrey.me?.footStartSeq;
    await until(() => (jeffrey.me?.footFrames ?? 0) >= 24, 5);
    jeffrey.control.fwd = -0.3; // (the second, thrown as the first comes round)
    await until(() => jeffrey.me?.footStartSeq !== first || (jeffrey.me?.footFrames ?? 0) >= 40, 3);
    jeffrey.control.fwd = 0.2;
    await until(() => jeffrey.me?.footStartSeq !== first && (jeffrey.me?.footFrames ?? 0) >= 15, 4);
    jeffrey.tuck(false); // (open: a layout, slower round)
    jeffrey.control.right = 0.6; // (and a twist, to his right)
    await until(() => !!jeffrey.me?.flipOpen, 1);
    jeffrey.control.right = 0;
    await until(() => (jeffrey.me?.footFrames ?? 0) >= (jeffrey.me?.flipTicks ?? 0) - 3, 5);
    await slowing;
    await ramp(1, 0.35);
    cue('scream', jeffrey); // 😱 rax's own fall scream, from his mouth, until the water
    // 👁️ The fall screen: into his eyes (his body not drawn), the crosshair up, the water rushing at the
    // lens: a look fixed below and ahead of him, so it is the water that moves.
    unseen(jeffrey);
    hud({ crosshair: true });
    camera.shot({ kind: 'follow', who: 'jeffrey', back: 0, up: 0, ahead: 5, lookY: -9, focalLength: 16, aperture: 8, shake: 1.6, within: false });
    for (let i = 0; i < 360 && !jeffrey.me?.swimming; i++) await wait(1 / 60); // (the rest of the forty metres: well under a second)
    jeffrey.control.fwd = 0;
    // The hit: white, the crosshair gone, and out to the drone over the splash.
    flash(0.45);
    hud({ crosshair: false });
    unseen(jeffrey, false);
    cue('splash', jeffrey);
    camera.shot({ kind: 'follow', who: 'jeffrey', back: 2.6, up: 1.6, side: -1.2, zoom: 1, smooth: 3, within: false });
    await wait(0.9);

    // 7. From the water: the camcorder held at the surface, looking up the face at the crew forty metres
    // over, small against the sky; then the long zoom, the rocker held at one speed up to 650 mm as prutti yells, a
    // touch past and pulled back, and across to nova. (At that length a camcorder steadies itself: less shake.)
    // (Out on the water, twenty metres from the edge: the line up to them clears the stairs on the face, and the lip shows them from the waist up.)
    const SURFACE = [0.4, DIVE_WATER.level + 0.45, 16];
    const long = { kind: 'still', at: SURFACE, look: 'prutti', lookY: -0.2, aperture: 2.8, shake: 0.35, float: 0.8, within: false };
    camera.shot({ ...long, focalLength: 24, shake: 1.2, float: 2 });
    await wait(1.0);
    camera.shot({ ...long, focalLength: 24, focalLengthTo: 650, seconds: 2.6, ease: 'linear', autofocus: { hunt: 0.4, lag: 0.25 } }, { cut: false });
    await wait(0.5);
    tags(false); // (names off as the lens closes in: from below at 650 mm a name over a head lands on the face)
    prutti.emote('cheer', 3); // (both arms up as he yells down at the water, nova clapping beside him)
    nova.emote('clap', 3);
    const lets = line(prutti, 'LETS GOOOOO!');
    await wait(2.2);
    camera.shot({ ...long, focalLength: 650, focalLengthTo: 560, seconds: 0.4, ease: 'out', autofocus: { hunt: 0.3, lag: 0.2 } }, { cut: false });
    await lets;
    camera.shot({ ...long, lookTo: 'nova', focalLength: 560, seconds: 0.7, ease: 'inOut' }, { cut: false });
    nova.emote('point', 2.4); // (down at him in the water)
    prutti.emote('wave', 3.4); // (and prutti waves down at the camera)
    await line(nova, 'first try!!');
    await card('dive', '', 1.5);
    await mark('', 3.2); // 🟥🟩🟦 (the rax mark typed on as the game draws it: overlay.mjs paintMark)
    await fade(1, 0.8);
    for (const stop of eyes) stop();
  },
};
