// 🛹 Skate moves: a study, not a story (2026-12-13, @jeffrey: "first try some simple over the shoulder ones / about jumping and
// ducking and flipping and sliding"). One take over @prutti's shoulder as he rides round the court of the origin bowl, and the four
// moves the board has, one at a time with room between: an ollie, a duck, a kickflip off the duck, a powerslide.
//
//   node rax/film/shoot.mjs skate-moves --offline

const ROOM = 'origin';
const BOARD = { id: 'skateboard-moves', at: [0, -6], yaw: 90 }; // (on the court, south of the drain, nose east)
const CRUISE = 7.5; // m/s: quick enough to look like riding, slow enough to stay on the court as he circles
let app = null;
const log = (...a) => console.error('skate-moves:', ...a);

// Stepped on while walking, as a player gets on one (skateboard.mjs: a board is mounted by stepping onto it moving).
async function stepOn(actor, [x, z], wait) {
  for (let i = 0; i < 240 && !actor.body().bike; i++) {
    const me = actor.me, d = Math.hypot(x - me.x, z - me.z);
    actor.control.yaw = ((Math.atan2(x - me.x, z - me.z) * 180) / Math.PI + 360) % 360;
    actor.control.fwd = 0.35;
    if (d < 0.5) actor.control.bike = true;
    await wait(1 / 60);
  }
  actor.control.fwd = 0;
  if (!actor.body().bike) throw Error(`@${actor.handle} did not get on the board`);
}

export default {
  name: 'skate-moves',
  size: [1080, 1920],
  fps: 60,
  look: 'tape',
  hour: 17.2,
  room: ROOM,
  handles: ['prutti'],
  colors: { // (@prutti in his orange, as in dive-group.mjs)
    prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })),
  },
  set(studio) { app = studio.app; },
  async direct({ cast, camera, cue, ramp, wait, roll, fade, tags, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.2, wind: 3 });
    await camera.cut(ROOM);
    const [bx, bz] = BOARD.at;
    const prutti = await cast('prutti', { room: ROOM, at: [bx - 1.2, bz], facing: 90 });
    const match = app.rooms.get(ROOM).match;
    match.bikes = match.bikes.filter((b) => b.id !== BOARD.id);
    const home = { x: bx, z: bz, y: 1.65, yaw: BOARD.yaw };
    match.bikes.push({ id: BOARD.id, ...home, home, rider: -1, vy: 0, lidAt: -999 });
    await wait(0.3);
    tags(false);
    await stepOn(prutti, [bx, bz], wait);

    // 🔄 Round the court on a circle of RING metres about the drain: he leans toward the circle's line ahead of him (the stick
    // across as far as he is off it, skateboard.mjs turns the board against `right`), and kicks whenever he slows.
    const RING = 6;
    const speed = () => Math.hypot(prutti.body().vx || 0, prutti.body().vz || 0);
    const wrap = (d) => ((d + 540) % 360) - 180;
    let riding = true, holdSpeed = true, steering = true;
    const ride = (async () => {
      for (let f = 0; riding; f++) {
        const b = prutti.body(), r = Math.hypot(b.x, b.z) || 1;
        if (steering && speed() > 1) {
          const heading = (Math.atan2(b.vx, b.vz) * 180) / Math.PI, round = (Math.atan2(b.x, b.z) * 180) / Math.PI;
          const want = round - 90 - Math.max(-35, Math.min(35, (r - RING) * 12)); // (counter-clockwise seen from above, pulled in toward RING)
          prutti.control.right = Math.max(-1, Math.min(1, -wrap(want - heading) / 25));
          if (process.env.MOVES_TRACE && f % 15 === 0) log(`r ${r.toFixed(1)} heading ${heading.toFixed(0)} want ${want.toFixed(0)} right ${prutti.control.right.toFixed(2)} v ${speed().toFixed(1)}`);
        }
        if (holdSpeed) prutti.control.fwd = speed() < CRUISE ? 1 : 0; // (the stick held forward pushes, up to skateboard.mjs pushTop: let go, he rolls)
        if (r > 9.5 && f % 30 === 0) log(`out at r ${r.toFixed(1)}`);
        await wait(1 / 60);
      }
    })();
    // Over his right shoulder, close and a little low, looking down past him at the board.
    // 🎥 Two kinds of shot. Over the shoulder: at his head, just behind and to the right, looking ahead past him the way he rides.
    // And for each move, the angle that shows it, cut to as the move starts (follow shots keep his facing: side is to his right,
    // the outside of the circle; a negative back is in front of him).
    const OTS = { kind: 'follow', who: 'prutti', side: 0.5, back: 0.75, up: 0.15, ahead: 7, lookY: -1.2, focalLength: 18, aperture: 4, within: false }; // (looks 7 m past him: camera.mjs ahead)
    const ANGLES = {
      ollie: { kind: 'follow', who: 'prutti', side: 3.2, back: 0.2, up: -1.45, lookY: -1.0, focalLength: 22, aperture: 4, within: false }, // (side on, at the ground: the pop and the height)
      duck: { kind: 'follow', who: 'prutti', side: 2.6, back: 0.4, up: -0.7, lookY: -0.9, focalLength: 22, aperture: 4, within: false }, // (side on, at the waist: the knees)
      kickflip: { kind: 'follow', who: 'prutti', side: 1.3, back: -2.6, up: -1.4, lookY: -1.2, focalLength: 20, aperture: 4, within: false }, // (low, in front, looking back at the board)
      powerslide: { kind: 'follow', who: 'prutti', side: 2.6, back: -2.2, up: 0.6, lookY: -1.5, focalLength: 20, aperture: 4, within: false }, // (front three-quarter, above: the board coming round)
    };
    camera.shot(OTS);
    for (let i = 0; i < 600 && speed() < CRUISE - 0.5; i++) await wait(1 / 60);
    log(`cruising at ${speed().toFixed(1)} m/s`);
    camera.open(0);
    await roll();
    cue('wheels', prutti);
    await wait(1.6);

    // Each move is slowed while it happens, so it reads (the room slows; the camera keeps its own time).
    const slowly = async (seconds) => { await ramp(0.45, 0.12); await wait(seconds); await ramp(1, 0.2); };
    const move = (name) => { log(name); camera.shot(ANGLES[name]); };
    const between = async (seconds) => { camera.shot(OTS); await wait(seconds); };

    // 1. Ollie: down a moment to load, then A.
    move('ollie');
    prutti.control.down = true; await wait(0.3); prutti.control.down = false;
    cue('pop', prutti);
    prutti.control.jump = true; await wait(4 / 60); prutti.control.jump = false;
    await slowly(0.5);
    await wait(0.5);
    await between(1.3);

    // 2. Duck: B held, low over the board, then up again.
    move('duck');
    await wait(0.3);
    prutti.control.down = true; await wait(1.3); prutti.control.down = false;
    await wait(0.5);
    await between(1.3);

    // 3. Kickflip: down to load, then A and C together off the crouch (it pops higher from a crouch: world.mjs).
    move('kickflip');
    prutti.control.down = true; await wait(0.45); prutti.control.down = false;
    cue('pop', prutti);
    prutti.control.jump = true; prutti.flip(); await wait(4 / 60); prutti.control.jump = false;
    await slowly(0.6);
    await wait(0.5);
    await between(1.2);

    // 4. Powerslide: the stick back and across, the board side-on and the wheels scrubbing, to a stop.
    move('powerslide');
    await wait(0.2);
    holdSpeed = false; steering = false;
    cue('slide', prutti);
    prutti.control.fwd = -1; prutti.control.right = 0.8;
    for (let i = 0; i < 180 && speed() > 0.6; i++) await wait(1 / 60);
    log(`stopped at ${speed().toFixed(1)} m/s`);
    riding = false; await ride;
    prutti.control.fwd = 0; prutti.control.right = 0;
    cue('wheels-off', prutti);
    await wait(1.0);
    await fade(1, 0.4);
  },
};
