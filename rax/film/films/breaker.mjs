// 🌊 Breaker: @prutti skates the bowl, airs out over the rail into the sea, and the breaker brings a board back.
// (2026-12-13, @jeffrey: "why dont you consider a new reel / play using the bowl" — after two trial reels of the dive
// lost most people in the first seconds: the action is in the first frame, there is no screen in it, and it is short.)
import { HZ } from '../../world.mjs';
import { tide, SEA_PERIOD, WASH_AT } from '../../bowl-ship.mjs';
import { aim, turn } from '../camera.mjs';
import { clock } from '../clock.mjs';

const ROOM = 'origin'; // (the bowl is the home room: world.mjs)
const BOARD = { id: 'skateboard-film', at: [-11, 0], yaw: 90 }; // (east, across the court and up the far bank)
const JEFFREY = [0, 15.2], DECK_EYES = 5.8; // (on the north deck, where the board goes out east or west; eyes over the deck as rehearsed)
const BREAKER_AFTER = 2; // seconds after the splash the board's breaker comes (an even wash: bowl-ship.mjs, match.mjs washAshore)

let app = null;
const log = (...a) => console.error('breaker:', ...a);

// 👁️ The eyes, eased over `seconds`, to a point [x, y, z].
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

// 🛹 Walk across a board and onto it (a board is stepped on, moving: bike.mjs steppedOn), as a player's client does.
async function stepOn(actor, [x, z]) {
  await actor.face([x, z], 0.3);
  for (let i = 0; i < 400 && !actor.body().bike; i++) {
    const b = actor.body();
    actor.control.yaw = aim(b, { x, y: b.y, z }).yaw;
    actor.control.fwd = 0.35;
    if (Math.hypot(x - b.x, z - b.z) < 0.5) actor.control.bike = true;
    await clock.sleep(1000 / 60);
  }
  actor.control.fwd = 0;
  if (!actor.body().bike) throw Error(`@${actor.handle} could not step on the board at ${x}, ${z}`);
}

// 👀 One keeps their eyes on someone, eased after them, until `stop()`.
function watch(actor, who, at = 0) {
  let on = true;
  (async () => {
    while (on) {
      const me = actor.me, them = who.me;
      if (me && them) {
        const want = aim(me, { x: them.x, y: them.y - at, z: them.z });
        actor.control.yaw = (actor.control.yaw + turn(actor.control.yaw, want.yaw) * 0.25 + 360) % 360;
        actor.control.pitch += (Math.max(-85, Math.min(85, want.pitch)) - actor.control.pitch) * 0.25;
      }
      await clock.sleep(1000 / 30);
    }
  })();
  return () => { on = false; };
}

// 👀 One keeps their eyes on a point (`where()`, asked again each time) until `stop()`.
function watchPoint(actor, where) {
  let on = true;
  (async () => {
    while (on) {
      const me = actor.me;
      if (me) {
        const [x, y, z] = where(), want = aim(me, { x, y, z });
        actor.control.yaw = (actor.control.yaw + turn(actor.control.yaw, want.yaw) * 0.2 + 360) % 360;
        actor.control.pitch += (Math.max(-60, Math.min(60, want.pitch)) - actor.control.pitch) * 0.2;
      }
      await clock.sleep(1000 / 30);
    }
  })();
  return () => { on = false; };
}

// 🌊 The sea on the room's own ticks (so slow motion slows it too), set so the board's breaker comes `lead` seconds from now.
function seaFrom(match, lead) {
  const now = Date.now() / 1000, { cycle, age } = tide(now - WASH_AT);
  const k = cycle % 2 ? cycle + 1 : cycle + 2;
  const wash = now - age + (k - cycle) * SEA_PERIOD, tick0 = match.tick;
  match.now = () => (wash - lead) * 1000 + ((match.tick - tick0) * 1000) / HZ;
  match.lastWash = k - 1; // (so the jump to this time brings no wash of its own)
  return k;
}

export default {
  name: 'breaker',
  size: [1080, 1920],
  fps: 60,
  look: 'tape',
  hour: 17.2,
  room: ROOM,
  handles: ['jeffrey', 'prutti'],
  voices: { jeffrey: 'jeffrey', prutti: 'prutti' },
  lines: [
    ['prutti', 'watch this.'],
    ['jeffrey', 'PRUTTI!', { scream: true }],
    ['prutti', "i'm good!"],
    ['jeffrey', 'you dropped something.'],
  ],
  colors: { // (@prutti in his orange, as in dive-group.mjs)
    prutti: [[255, 214, 92], [250, 196, 70], [244, 178, 52], [236, 160, 40], [228, 142, 34], [214, 122, 30], [196, 104, 28]].map(([r, g, b]) => ({ r, g, b })),
  },
  set(studio) { app = studio.app; },
  async direct({ cast, camera, cue, line, ramp, wait, roll, fade, tags, weather }) {
    weather({ rain: 0, snow: 0, cloud: 0.2, wind: 4 });
    await camera.cut(ROOM);
    const jeffrey = await cast('jeffrey', { room: ROOM, at: JEFFREY, facing: 180 });
    Object.assign(jeffrey.body(), { y: DECK_EYES, vy: 0 }); // (cast sets x and z only: up on the deck, not inside the wall under it)
    const prutti = await cast('prutti', { room: ROOM, at: [BOARD.at[0] - 1.2, BOARD.at[1]], facing: 90 });
    const match = app.rooms.get(ROOM).match;
    match.bikes = match.bikes.filter((b) => b.id !== BOARD.id);
    const [bx, bz] = BOARD.at, home = { x: bx, z: bz, y: 1.65, yaw: BOARD.yaw };
    match.bikes.push({ id: BOARD.id, ...home, home, rider: -1, vy: 0, lidAt: -999 });
    await wait(0.3);
    tags(false);
    await stepOn(prutti, [bx, bz]);
    await prutti.face(90, 0.3);

    // 🔎 Where Prutti is, ten times a second, in the log (BREAKER_TRACE=1).
    let watching = !!process.env.BREAKER_TRACE;
    (async () => {
      while (watching) {
        const b = prutti.body();
        const j = jeffrey.body();
        if (j) log(`jeffrey t ${(clock.now() / 1000).toFixed(2)} x ${j.x.toFixed(2)} y ${j.y.toFixed(2)} z ${j.z.toFixed(2)} ground ${j.onGround ? 1 : 0} swim ${j.swimming ? 1 : 0}`);
        if (b) log(`t ${(clock.now() / 1000).toFixed(2)} x ${b.x.toFixed(2)} y ${b.y.toFixed(2)} z ${b.z.toFixed(2)} vy ${(b.vy || 0).toFixed(1)} ground ${b.onGround ? 1 : 0} board ${b.bike ? 1 : 0} pipe ${b.monowheel?.pipe ? 1 : 0} swim ${b.swimming ? 1 : 0} alive ${b.alive ? 1 : 0}`);
        await wait(0.1);
      }
    })();

    // 🦵 Kicks, four a second (the stick dipped and pushed up again: skateboard.mjs flickIn/flickOut), and the stick forward through every transition (the pump).
    let kicking = true;
    const kicks = (async () => {
      while (kicking) {
        prutti.control.fwd = 0.2; await wait(2 / 60);
        prutti.control.fwd = 1; await wait(13 / 60);
      }
    })();
    const airborne = async () => { for (let i = 0; i < 900 && !prutti.body().monowheel?.pipe; i++) await wait(1 / 60); return prutti.body(); };
    const landed = async () => { for (let i = 0; i < 900 && prutti.body().monowheel?.pipe; i++) await wait(1 / 60); };
    const LOW = { kind: 'follow', who: 'prutti', side: -1.5, back: 2.2, up: -1.05, lookY: -0.5, focalLength: 18, aperture: 4, within: false };
    camera.shot(LOW); // (settled on him all through the warm-ups, so the first frame is already on him)
    seaFrom(match, 600); // (one swell under the warm-ups and the take alike: how hard a wall throws him rides on it)
    // Warm-up airs, off the record, until he is going fast (how hard a wall throws him varies with the swell under the deck:
    // 15–20 m/s in rehearsal, off either wall). Under STRONG, letting go does not carry him over the rail.
    const STRONG = 16.5;
    for (let air = 1; air <= 10; air++) {
      const b = await airborne();
      log(`warm-up air ${air}: ${(b.vy || 0).toFixed(1)} m/s off the ${b.x > 0 ? 'east' : 'west'} wall`);
      await landed();
      const on = prutti.body();
      if (Math.hypot(on.x, on.z) > 14) { // (an air that drifts out lands him on the deck: back to the court with him, off the record)
        log(`warm-up air ${air} put him on the deck: back to the court`);
        Object.assign(on, { x: bx, z: bz, y: 1.7, vx: 0, vy: 0, vz: 0 });
        await prutti.face(90, 0.2);
        continue;
      }
      if (air >= 3 && (b.vy || 0) >= STRONG + 1) break;
    }
    const stopWatching = watch(jeffrey, prutti, 0.3);

    // 🎬 Roll, as he comes down into the bowl toward the far wall.
    for (let i = 0; i < 240 && Math.abs(prutti.body().x) > 7; i++) await wait(1 / 60); // (the camera behind him is clear of the bank)
    camera.open(0);
    await roll();
    cue('sea');
    cue('wheels', prutti);
    const said = line(prutti, 'watch this.');
    let b;
    for (let tries = 0; tries < 6; tries++) {
      b = await airborne();
      log(`the air: ${(b.vy || 0).toFixed(1)} m/s off the ${b.x > 0 ? 'east' : 'west'} wall`);
      if ((b.vy || 0) >= STRONG) break;
      await landed(); // (not this one: he rides it out and goes again)
      if (Math.hypot(prutti.body().x, prutti.body().z) > 14) throw Error('@prutti rode out onto the deck in the take: shoot again');
    }
    kicking = false; await kicks;
    const side = Math.sign(b.x);
    prutti.control.fwd = 0;
    prutti.flip();
    cue('pop', prutti);
    cue('wheels-off', prutti);
    // From the court, up the wall: the board turning over against the sky.
    camera.shot({ kind: 'still', at: [side * 5, 1.1, -2.6], look: [side * 14.2, 9.2, 0], focalLength: 24, aperture: 8, within: false });
    await wait(2 / 60);
    prutti.control.jump = true; // (a fresh A in the air lets go of the rim: early, so the time left in the air carries him over the rail)
    await ramp(0.42, 0.18);
    await wait(0.55);
    cue('scream', prutti);
    const shout = said.then(() => line(jeffrey, 'PRUTTI!'));
    await ramp(1, 0.25);
    // Out over the sea, looking back: he comes over the rail toward the lens and drops past it.
    camera.shot({ kind: 'still', at: [side * 23, 8.5, 6.5], look: [side * 17, 2.5, 0], focalLength: 20, aperture: 5.6, focusOn: 'prutti', within: false });
    for (let i = 0; i < 240 && !prutti.body().swimming; i++) await wait(1 / 60);
    if (!prutti.body().swimming) throw Error(`@prutti did not reach the sea (at ${JSON.stringify(prutti.at)})`);
    cue('splash', prutti);
    cue('underwaterCry', prutti);
    match.waveDeliveries = true; // Only this film's private room needs the scripted board return.
    seaFrom(match, BREAKER_AFTER + 1.4); // (on the cut to the water: the sea moves on unseen, and the board's breaker is due)
    // ☁️ He has eight seconds at sea, then sinks (world.mjs SWIM_TICKS) and drops back in out of the sky (match.mjs reborn): heard from here on.
    const reborn = (async () => { for (let i = 0; i < 60 * 30 && !(prutti.body().y > 12); i++) await wait(1 / 60); return prutti.body().y > 12; })();
    // Out over the sea and up, looking back: him in the water, the bowl behind him, and the breaker coming over it.
    const facing = watchPoint(prutti, () => [0, 4, 0]);
    const p = prutti.body(), out = Math.hypot(p.x, p.z), ux = p.x / out, uz = p.z / out;
    camera.shot({ kind: 'still', at: [p.x + ux * 7 - uz * 2, 7.5, p.z + uz * 7 + ux * 2], look: [p.x * 0.7, 0, p.z * 0.7], focalLength: 20, aperture: 8, focusOn: 'prutti', within: false });
    await wait(1.4);
    cue('breath', prutti);
    await shout;
    await wait(0.2);
    await line(prutti, "i'm good!");
    for (let i = 0; i < 600 && !match.bikes.some((x) => x.id.startsWith('skateboard-wave-')); i++) await wait(1 / 60);
    cue('breaker');
    log(`the breaker at ${(clock.now() / 1000).toFixed(2)}`);
    await wait(1.6);
    // The board it leaves, sliding down the bank to the drain, and Jeffrey looking at it.
    const wave = () => match.bikes.find((x) => x.id.startsWith('skateboard-wave-'));
    stopWatching();
    if (!wave()) throw Error('the breaker brought no board');
    facing();
    const eyesOn = watchPoint(jeffrey, () => { const x = wave(); return x ? [x.x, 1.2, x.z] : [0, 1.2, 0]; });
    const w0 = wave();
    // Over his shoulder, down into the bowl: held while Prutti goes under, unseen.
    const dropped = wait(1.2).then(() => line(jeffrey, 'you dropped something.'));
    camera.shot({ kind: 'still', at: [0.9, 8.4, 18.6], look: [w0.x * 0.6, 1.5, w0.z * 0.6], focalLength: 20, aperture: 8, within: false });
    await dropped;
    if (!(await reborn)) throw Error('@prutti never came back out of the sky');
    eyesOn();
    log(`back in the sky at ${(clock.now() / 1000).toFixed(2)}`);
    const board = wave();
    // (The director marks where he lands, as cast does: a stride behind the board, on its line.)
    const by = (board.yaw * Math.PI) / 180;
    Object.assign(prutti.body(), { x: board.x - Math.sin(by) * 1.1, z: board.z - Math.cos(by) * 1.1 });
    prutti.control.yaw = board.yaw;
    // From the court, up at the sky over the board: he drops in.
    camera.shot({ kind: 'still', at: [board.x * 0.3 + 2.5, 1.2, board.z * 0.3 + 2.5], look: [board.x, 3.2, board.z], focalLength: 20, aperture: 8, focusOn: 'prutti', within: false });
    for (let i = 0; i < 600 && !(prutti.body().onGround && prutti.body().y < 3); i++) await wait(1 / 60);
    log(`landed at ${(clock.now() / 1000).toFixed(2)}`);
    camera.shot(LOW);
    await stepOn(prutti, [board.x, board.z]);
    cue('wheels', prutti);
    kicking = true;
    const away = (async () => { while (kicking) { prutti.control.fwd = 0.2; await wait(2 / 60); prutti.control.fwd = 1; await wait(13 / 60); } })();
    await wait(1.4);
    kicking = false; await away;
    watching = false;
    await fade(1, 0.4);
  },
};
