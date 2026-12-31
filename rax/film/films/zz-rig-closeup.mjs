// 🔬 A scratch film for checking bodies up close (2026-12-08): one actor on
// the dive ledge, the camera a metre or two off, through idle, walk, run,
// crouch, jump, the three flips and a swim. Each pose is captioned so a frame
// can be found by its words.
import { DIVE_ROOM } from '../../dive.mjs';

export default {
  name: 'zz-rig-closeup',
  size: [1280, 720],
  fps: 60,
  room: DIVE_ROOM,
  handles: ['kip'],
  async direct({ cast, camera, caption, wait, roll, fade }) {
    await camera.cut(DIVE_ROOM);
    const kip = await cast('kip', { room: DIVE_ROOM, at: [-5, -6], facing: 90 });
    await camera.sees('kip');
    const c = kip.control;
    const near = (back, side, up = 0.25, zoom = 1.3) => camera.shot({ kind: 'follow', who: 'kip', back, up, side, zoom, smooth: 6 });
    near(1.4, 0.7);
    await wait(0.5);
    await roll();
    fade(0, 0);
    caption('idle over shoulder'); await wait(1.6);
    caption('idle front'); near(-1.5, 0.5, -0.1); await wait(1.8);
    caption('idle side'); near(0, 1.6, 0); await wait(1.6);
    caption('walk'); near(1.5, 0.9); c.fwd = 0.35; await wait(2.2);
    caption('walk side'); near(0, 1.7, 0); await wait(1.6);
    c.fwd = 0; await kip.face(270, 0.4);
    caption('run'); near(1.8, 1.0); c.fwd = 1; await wait(1.5);
    caption('run side'); near(0, 2.0, 0); await wait(1.2);
    c.fwd = 0; await wait(0.5);
    caption('crouch'); near(1.5, 0.8); kip.tuck(true); await wait(1.6);
    kip.tuck(false);
    caption('crouch front'); near(-1.5, 0.4); kip.tuck(true); await wait(1.4); kip.tuck(false);
    caption('jump'); near(1.8, 1.0, 0.1); kip.jump(); await wait(1.4);
    caption('backflip'); near(0, 2.4, 0); kip.jump(); await wait(0.2); kip.tuck(true); c.fwd = -1; await wait(0.9); kip.tuck(false); c.fwd = 0; await wait(0.8);
    caption('front flip'); kip.jump(); await wait(0.2); kip.tuck(true); c.fwd = 1; await wait(0.9); kip.tuck(false); c.fwd = 0; await wait(0.8);
    caption('side flip'); near(-2.4, 0, 0); kip.jump(); await wait(0.2); kip.tuck(true); c.right = 1; await wait(0.9); kip.tuck(false); c.right = 0; await wait(0.8);
    // Into the water off the lip, and swimming.
    caption('');
    await kip.face(0, 0.4);
    near(2.4, 1.2, 0.8, 1);
    c.fwd = 1;
    for (let i = 0; i < 240 && (kip.at?.z ?? -9) < -3.6; i++) await wait(1 / 60);
    await wait(2.2);
    caption('swim'); near(1.6, 0.9, 0.3, 1.2); c.fwd = 0.6; await wait(2.5);
    caption('swim side'); near(0, 1.8, 0.1, 1.2); await wait(2);
    c.fwd = 0;
    caption('tread'); await wait(1.5);
  },
};
