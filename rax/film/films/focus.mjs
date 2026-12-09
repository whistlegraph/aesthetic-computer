// 🔭 "focus": the film camera's lens at its extremes, in the lobby courtyard.
// A rack between a face at arm's length and a friend across the yard, follow
// focus on a runner coming down the walk at the lens, a dolly zoom (the
// camera backs away while the lens lengthens, so she holds her size and the
// tower swells behind her), and an orbit wide open with a lamp post wiping
// through the foreground. Every shot sets focalLength (mm, a 24 mm short
// gate), aperture (f-number) and focusDistance (metres) or lets focus track
// the shot's subject (camera.mjs). A study @jeffrey asked for (2026-12-08).
//
// The courtyard (elevator.mjs, view.mjs): the lobby's glass front at z 1.2,
// a paved walk down the middle (|x| < 1.6), planters a walker cannot cross
// at (±5, −3.4), 2.2 m square, and lamps at x ±2.3, z −2.2 and −6.2. The
// east side is the range (armory.mjs: straw men and zombies along x 7, the
// ball dispenser at 3, −5), so the long setups look from the west.
const deg = Math.PI / 180;
// A point `d` metres from `from` along bearing `yaw` (0 along +z, 90 along +x).
const along = (from, yaw, d, y = from[1]) => [from[0] + Math.sin(yaw * deg) * d, y, from[2] + Math.cos(yaw * deg) * d];

// 1. The rack: from the courtyard's south-west corner, looking north-east.
const RACK = [-6.5, 1.55, -7.0], RACK_YAW = 54.8;
const NEAR = along(RACK, RACK_YAW - 5, 1.8), FAR = along(RACK, RACK_YAW + 5, 9);
const RACK_LOOK = along(RACK, RACK_YAW, 5, 1.6);
const rack = (from, to, seconds = 0.9) => ({ kind: 'still', at: RACK, look: RACK_LOOK, focalLength: 85, aperture: 1.4, focusDistance: from, focusDistanceTo: to, seconds, ease: 'inOut' });

// 2. Follow focus: down the walk from the door to the lens at its south end.
const DOOR_STEP = [0, 0.4], RUN_END = [0.3, -5.9], LOW = [0.45, 1.25, -7.5];

// 3. The dolly zoom: from her, out along the line to the south-west corner, 2 m to 9 m, the lens 24 → 108 mm.
const AWAY = Math.atan2(-6.8 - FAR[0], -7.2 - FAR[2]) / deg;
const DOLLY_NEAR = along([FAR[0], 1.5, FAR[2]], AWAY, 2), DOLLY_FAR = along([FAR[0], 1.5, FAR[2]], AWAY, 9);

export default {
  name: 'focus',
  size: [1280, 720],
  fps: 60,
  hour: 16.9, // late afternoon: low warm light, long shadows to blur
  handles: ['jeffrey', 'kip', 'nova'],
  async direct({ cast, camera, card, caption, wait, roll, fade }) {
    const aside = () => {}; // (a walk off-screen that stops short is no matter)
    const kip = await cast('kip', { at: [NEAR[0], NEAR[2]], facing: RACK_YAW + 180 });
    const nova = await cast('nova', { at: [FAR[0], FAR[2]], facing: RACK_YAW + 180 });
    const jeffrey = await cast('jeffrey', { at: DOOR_STEP, facing: 180 });
    await camera.sees('nova');
    kip.face([FAR[0], FAR[2]], 0.1).catch(aside);

    // 0. Out of focus to begin: 85 mm at f/1.4 focused a hand's width off the glass.
    camera.shot(rack(0.3, 0.3));
    fade(1, 0);
    await wait(0.4);
    await roll();
    camera.open(0.8);
    await card('focus', '85 mm  f/1.4', 2.2);
    // …and the world resolves on her, nine metres off.
    camera.shot(rack(0.3, 9, 1.6), { cut: false });
    caption('rack focus');
    await wait(2.2);
    // 1. He turns to the lens and speaks: the focus comes to him.
    await kip.face([RACK[0], RACK[2]], 0.4);
    camera.shot(rack(9, 1.8, 0.8), { cut: false });
    kip.say('over here');
    await wait(1.8);
    // She answers: back across the yard.
    camera.shot(rack(1.8, 9, 0.8), { cut: false });
    nova.say('no, here');
    await wait(1.8);

    // 2. Follow focus: jeffrey runs down the walk at the lens, past her; focus holds him all the way in.
    caption('follow focus, 85 mm f/1.4');
    kip.walkTo(-2.0, -6.6, { pace: 0.5 }).catch(aside); // (out of the dolly's way)
    camera.shot({ kind: 'still', at: LOW, look: 'jeffrey', smooth: 7, focalLength: 85, aperture: 1.4 });
    await wait(0.5);
    await jeffrey.walkTo(RUN_END[0], RUN_END[1], { pace: 1, turnFirst: 0 }).catch(aside);
    await wait(0.4);
    // …and as he stops, the lens pulls back to 24 mm and stops down for the whole yard.
    camera.shot({ kind: 'still', at: LOW, look: 'jeffrey', smooth: 7, focalLength: 85, focalLengthTo: 24, aperture: 1.4, apertureTo: 4, seconds: 1.2 }, { cut: false });
    await wait(1.7);

    // 3. The dolly zoom: she keeps her size while the camera backs away and the lens lengthens.
    caption('dolly zoom, 24 to 108 mm f/1.4');
    await nova.face([DOLLY_FAR[0], DOLLY_FAR[2]], 0.3);
    camera.shot({ kind: 'move', from: DOLLY_NEAR, to: DOLLY_FAR, look: 'nova', focalLength: 24, focalLengthTo: 108, aperture: 1.4, seconds: 4.5, ease: 'inOut' });
    await wait(4.9);
    // …and back in, fast.
    camera.shot({ kind: 'move', from: DOLLY_FAR, to: DOLLY_NEAR, look: 'nova', focalLength: 108, focalLengthTo: 24, aperture: 1.4, seconds: 1.4, ease: 'inOut' }, { cut: false });
    await wait(1.9);

    // 4. Round her, wide open: the courtyard turns in the blur behind and the lamp post wipes past in front.
    caption('orbit, 50 mm f/1.2');
    camera.shot({ kind: 'orbit', around: 'nova', radius: 1.9, height: 1.55, period: 9, phase: AWAY, focalLength: 50, aperture: 1.2 });
    await wait(4.5);
    caption('');
    await fade(1, 0.8);
  },
};
