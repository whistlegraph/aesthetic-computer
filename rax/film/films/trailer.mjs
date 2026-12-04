// 🎬 "trailer": a machinima scene on origin (world.mjs HOME_ROOM), the round
// roof of the tower, and the source of rax.ac's link-card clip and still
// (index.html's og:video and og:image). Up the tower's face in late gold
// light; two neighbours at the rim talk the way people in a game talk, heads
// nodding to their lines; a third takes the gun from the middle and the
// weather turns as the heads fly in; out until the tower stands alone on its
// small planet in the rain. No shooting and no bites on camera: nobody is
// taken apart.
// The neighbours are invented (as in tower.mjs): nobody real is in a film,
// and the names over the lab's bikes (real handles) are taken off.
const HANDLES = [];
for (let i = 1; i < 3076; i++) HANDLES.push(`neighbor${i.toString(36)}`); // (a full tower: every handle a floor)

// Where they stand: at the south rim, looking out; the gun is in the middle.
const A = [-0.9, -11.6], B = [0.9, -11.6], C = [-6, -4];

export default {
  name: 'trailer',
  size: [1280, 720],
  fps: 30,
  room: 'origin',
  hour: 16.9, // late afternoon, by the sky's six-to-six day: low warm light
  handles: HANDLES,
  async direct({ cast, camera, caption, card, wait, roll, fade, weather, tags }) {
    tags(false);
    weather({ cloud: 0.1, wind: 2, gust: 3, from: 250 });
    const a = await cast('neighbor1', { room: 'origin', at: A, facing: 180 });
    const b = await cast('neighbor2', { room: 'origin', at: B, facing: 180 });
    const c = await cast('neighbor3', { room: 'origin', at: C, facing: 120 });
    await camera.sees('neighbor1');
    // 🗣️ A line: the words at the foot of the frame, and the head nodding while they are said (the way a body in a game talks).
    const talk = async (who, name, line, seconds = 2.2) => {
      caption(`${name}: ${line}`);
      const end = Date.now() + seconds * 1000;
      for (let k = 0; Date.now() < end; k++) { who.control.pitch = k % 2 ? -7 : 5; await wait(0.16); }
      who.control.pitch = 0;
      caption('');
      await wait(0.35);
    };

    // 1. Far below, up the tower's face to its roof.
    camera.shot({ kind: 'move', from: [-30, -105, -48], to: [-14, -4, -30], look: [0, 2, -8], seconds: 6.5, ease: 'inOut', within: false });
    fade(1, 0);
    await wait(0.3);
    await roll();
    camera.open(0.6);
    await wait(6.2);

    // 2. At the rim: the two from behind, the sky in front of them.
    camera.shot({ kind: 'move', from: [2.2, 2.0, -8.4], to: [1.4, 1.85, -9.4], look: [0, 1.5, -13], seconds: 4, ease: 'out', within: false });
    await wait(1.6);
    await talk(a, 'one', 'why are we up here');
    await Promise.all([a.face(90, 0.5), b.face(270, 0.5)]);
    // Close: the second, past the first's shoulder.
    camera.shot({ kind: 'still', at: [-1.9, 1.95, -11.1], look: [0.9, 1.6, -11.6], smooth: 3, within: false });
    await talk(b, 'two', 'everybody has a floor. this is the roof.');
    // Close: the first, past the second's.
    camera.shot({ kind: 'still', at: [1.9, 1.95, -11.1], look: [-0.9, 1.6, -11.6], smooth: 3, within: false });
    await talk(a, 'one', 'i have a floor?');
    camera.shot({ kind: 'still', at: [-1.9, 1.95, -11.1], look: [0.9, 1.6, -11.6], smooth: 3, within: false });
    await talk(b, 'two', 'floor 2,212.');
    camera.shot({ kind: 'still', at: [1.9, 1.95, -11.1], look: [-0.9, 1.6, -11.6], smooth: 3, within: false });
    await talk(a, 'one', '...that is a lot of floors.', 2.4);

    // 3. The third walks to the middle and takes the gun; the sky starts to go.
    weather({ cloud: 0.6, wind: 6, gust: 10, from: 250 });
    camera.shot({ kind: 'follow', who: 'neighbor3', back: 3.2, up: 0.9, side: 1.1 });
    await c.walkTo(0, 0, { pace: 0.55 });
    camera.shot({ kind: 'still', at: [1.6, 1.8, -1.6], look: 'neighbor3', smooth: 4 });
    await c.face([0, -11.6], 0.5);
    await talk(c, 'three', 'guys. the sky is doing the thing.', 2.4);

    // 4. The weather turns as the heads come in: everyone in one frame, the rim and the middle.
    weather({ cloud: 0.95, rain: 0.8, wind: 12, gust: 20, from: 230 });
    camera.shot({ kind: 'orbit', around: [0, 1.4, -5.5], radius: 11, height: 2.6, period: 26, phase: 0.6, within: false });
    await Promise.all([a.face(0, 0.5), b.face(0, 0.5), c.face(200, 0.5)]);
    await talk(b, 'two', 'is that a head', 1.6);
    // 5. Out and up before the heads reach anyone (no one is bitten on camera, and they leave while the tower is small), and the last line said over it.
    camera.shot({ kind: 'move', from: [0, 6, -18], to: [0, 70, -110], look: [0, -30, 0], seconds: 7, ease: 'inOut', within: false });
    await wait(0.9); // (a clean frame first: the link card's still is taken here)
    caption('one: that is a lot of heads.');
    await wait(1.6);
    caption('');
    for (const who of [a, b, c]) who.leave();
    await wait(4.5);
    await card('rax', 'rax.ac', 2.6);
    await fade(1, 0.6);
    await wait(0.2);
  },
};
