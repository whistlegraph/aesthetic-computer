// 🤿 "dive": a crew at the cliff (dive.mjs), one after another off the ledge
// into the basin: a front flip, a backflip, a plain leap. The camera stands
// where a friend with a phone would: behind on the rock, then down at the
// water looking up. A first try at the crew videos @jeffrey wants the
// avatars to make (2026-12-08).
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
    const crew = {
      kip: await cast('kip', { room: DIVE_ROOM, at: [-1.5, -6.4], facing: 0 }),
      nova: await cast('nova', { room: DIVE_ROOM, at: [0.4, -7.2], facing: 0 }),
      rue: await cast('rue', { room: DIVE_ROOM, at: [2.2, -6.8], facing: 0 }),
    };
    await camera.sees('rue');
    // Run off the edge, jump at the lip, and (`flip`: 1 forward, -1 back) tuck in the air.
    const leap = async (a, { flip = 0, at = LIP + 0.35 } = {}) => {
      a.control.yaw = 0;
      a.control.fwd = 1;
      for (let i = 0; i < 300 && (a.at?.z ?? -9) < at; i++) await wait(1 / 60);
      a.jump();
      await wait(0.25);
      if (flip) { a.control.fwd = flip; a.tuck(true); }
      await wait(0.9);
      a.tuck(false);
      a.control.fwd = 0;
    };
    // From the far wall, high: the ledge, the drop and the water.
    camera.shot({ kind: 'still', at: [-5.5, 3.2, 7.4], look: [0, -4, -4.5] });
    fade(1, 0);
    await wait(0.4);
    await roll();
    camera.open(0.6);
    await card('dive', 'a crew at the cliff', 2.2);
    // Kip: over the shoulder on the rock, the run and a front flip.
    camera.shot({ kind: 'follow', who: 'kip', back: 2.8, up: 0.9, side: 0.6, smooth: 6 });
    await wait(0.6);
    caption('kip: front flip');
    const kip = leap(crew.kip, { flip: 1 });
    await wait(0.7);
    camera.shot({ kind: 'still', at: [-2.4, 1.4, LIP + 0.8], look: 'kip', smooth: 8 }); // (a drone just out past the lip, watching them go down)
    await kip;
    await wait(1.4);
    // Nova: from down at the water, looking up at the lip, a backflip.
    caption('nova: backflip');
    camera.shot({ kind: 'still', at: [-3.5, -13.6, 5.5], look: [0.4, -1, LIP], zoom: 1.1 });
    await crew.nova.walkTo(0.4, -5.6, { pace: 0.6 }).catch(() => {}); // (a step nearer the edge; a take never stops for it)
    await wait(0.4);
    camera.shot({ kind: 'still', at: [-3.5, -13.6, 5.5], look: 'nova', smooth: 5, zoom: 1.1 });
    await leap(crew.nova, { flip: -1 });
    await wait(1.6);
    // Rue: the drone's view, sweeping round the drop as they leap.
    caption('rue: the leap');
    camera.shot({ kind: 'move', from: [6.8, 2.5, -2], to: [4.5, -9, 6.5], look: 'rue', seconds: 4.2, ease: 'inOut' });
    await wait(0.5);
    await leap(crew.rue);
    await wait(2.6);
    // All three in the water.
    caption('');
    camera.shot({ kind: 'move', from: [0, -9, -3.2], to: [0, -12.5, 1], look: [0, -15, 5], seconds: 4, ease: 'out' });
    await wait(4);
    await fade(1, 0.8);
  },
};
