// 🤿 "dive": a crew at the cliff (dive.mjs), shot the way a skate video is:
// one take, no cuts, a drone that never leaves the one doing it. It opens
// close on kip's face, the crew talking him into it, swings round over his
// shoulder to the drop, and tracks him off the edge, through the flip and
// down into the water, then settles on the crew as they lose it. A first
// try at the crew videos @jeffrey wants the avatars to make (2026-12-08).
import { DIVE_ROOM } from '../../dive.mjs';

const LIP = -4;
export default {
  name: 'dive',
  size: [1280, 720],
  fps: 60,
  room: DIVE_ROOM,
  handles: ['kip', 'nova', 'rue'],
  async direct({ cast, camera, card, caption, wait, roll, fade }) {
    await camera.cut(DIVE_ROOM);
    // Kip back from the edge for a run-up; nova and rue at the lip, looking over.
    const kip = await cast('kip', { room: DIVE_ROOM, at: [0, -6.9], facing: 0 });
    const nova = await cast('nova', { room: DIVE_ROOM, at: [-1.7, LIP - 0.5], facing: 30 });
    const rue = await cast('rue', { room: DIVE_ROOM, at: [1.8, LIP - 0.6], facing: 320 });
    await camera.sees('rue');
    const say = async (line, seconds) => { caption(line); await wait(seconds); };

    // 1. Close on kip's face (the drone in front of him, low), the crew talking.
    camera.shot({ kind: 'follow', who: 'kip', back: -1.15, up: 0.05, side: 0.25, zoom: 1.5, smooth: 3 });
    fade(1, 0);
    await wait(0.6);
    await roll();
    fade(0, 0.8);
    await wait(0.9);
    await say('nova: hey bro you gonna jump it?', 2.2);
    kip.control.pitch = -35; // (a look down at the drop)
    await say('kip: ...', 1.4);
    await say('rue: send it!!', 1.4);
    kip.control.pitch = 0;
    // 2. Round over his shoulder, the drop past him: one move, no cut.
    camera.shot({ kind: 'follow', who: 'kip', back: 1.3, up: 0.35, side: 0.6, zoom: 1.25, smooth: 1.6 });
    await say('kip: ok ok ok', 1.6);
    await say('nova: 3 . . 2 . . 1', 1.8);
    caption('');
    // 3. He goes: the drone pulls back and tracks him off the lip, through the flip and down.
    // (within: false: the basin runs out to z 24, past the 7.6 m fence a shot keeps by default, so a fenced drone stops at the lip's edge of the room and he falls away from it.)
    // (smooth 14: falling at up to 30 m/s, a drone that catches up at 6 a second hangs ~7 m above him by the water and the flip reads as a speck.)
    camera.shot({ kind: 'follow', who: 'kip', back: 3, up: 1.1, side: 1.1, zoom: 1, smooth: 14, within: false });
    kip.control.yaw = 0;
    kip.control.fwd = 1;
    for (let i = 0; i < 300 && (kip.at?.z ?? -9) < LIP + 0.35; i++) await wait(1 / 60);
    kip.jump();
    // The drone dives after him: closer and longer, no cut, so the flip fills the frame on the way down.
    camera.shot({ kind: 'follow', who: 'kip', back: 2.2, up: 0.6, side: 0.9, zoom: 1.5, smooth: 10, within: false }, { cut: false });
    await wait(0.22);
    kip.tuck(true); // (forward held: a front flip)
    await wait(0.9);
    kip.tuck(false);
    kip.control.fwd = 0;
    nova.face([0, 8]); rue.face([0, 8]);
    for (let i = 0; i < 360 && !kip.me?.swimming; i++) await wait(1 / 60); // (forty metres: about three seconds in the air)
    await wait(0.5);
    // 4. In the water: the drone settles low over it, the crew at the top losing it.
    camera.shot({ kind: 'follow', who: 'kip', back: 3.6, up: 1.8, side: -1.4, zoom: 1, smooth: 1.2, within: false });
    await say('rue: LETS GOOOOO', 1.6);
    await say('nova: clean!!', 1.4);
    caption('');
    await card('dive', 'kip  -  first try', 2.4);
    await fade(1, 0.8);
  },
};
