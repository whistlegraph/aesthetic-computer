// 🔫 What is seen of the Beretta (beretta.mjs) besides its frame: the slide and
// the grip, its rounds in the air, the brass it throws, and its smoke, which is
// real smoke in the room's own wind (smoke.mjs).
import { BERETTA, BERETTA_SLIDE, BERETTA_GRIP, BERETTA_LIFT } from './beretta.mjs';
import { sourceGeometry } from './object-language.mjs';
import { gripPoint } from './sights.mjs';
import { puff } from './smoke.mjs';
import { setSkin, SKIN_FLOATS, STEEL_SURFACE } from './skin.mjs';

const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
const smooth = k => k * k * (3 - 2 * k);
// How the hand takes it, over the gun's own moving parts: up and back at once, then settling; and tipped over to load.
export function berettaHand(since, loading, still) {
  const t = since / 1000, k = since < 0 || t > .45 ? 0 : t < .018 ? t / .018 : Math.exp(-(t - .018) * 11);
  const turn = loading == null ? 0 : smooth(clamp(loading * 7, 0, 1)) * (1 - smooth(clamp((loading - .86) * 7, 0, 1)));
  const jolt = loading == null ? 0 : Math.exp(-(((loading - .72) / .018) ** 2)) + .8 * Math.exp(-(((loading - .9) / .016) ** 2)); // (the magazine home, the slide shut)
  const m = still ? .2 : 1;
  return { up: m * (.2 * k + .05 * jolt) + .1 * turn, back: m * .06 * k - .1 * turn, rise: m * .02 * k + .09 * turn, roll: .85 * turn - m * .05 * k };
}

export function createBeretta(model, smokeModel) {
  const slide = sourceGeometry({ name: 'Beretta slide', source: BERETTA_SLIDE }), grip = sourceGeometry({ name: 'Beretta grip', source: BERETTA_GRIP });
  // Things turned on a lathe along +z: [z, radius, ink] from one end to the other. Polished, as the gun is.
  const turned = (rings, sides = 10) => {
    const made = model(({ quad }) => {
      const at = ([z, r], k) => { const a = k / sides * Math.PI * 2; return [Math.cos(a) * r, Math.sin(a) * r, z]; };
      for (let i = 1; i < rings.length; i++) for (let k = 0; k < sides; k++)
        quad(at(rings[i - 1], k), at(rings[i - 1], k + 1), at(rings[i], k + 1), at(rings[i], k), rings[i][2]);
    });
    const skin = new Float32Array(made.length / 18 * SKIN_FLOATS);
    for (let i = 0; i < skin.length; i += SKIN_FLOATS) skin[i] = STEEL_SURFACE;
    setSkin(made, skin);
    return made;
  };
  const copper = 0xe08a4e, brass = 0xf0c25a, dark = 0x6e5220;
  const round = turned([[-.075, 0, copper], [-.075, .024, 0xc9743c], [.012, .027, copper], [.045, .0215, copper], [.07, .012, 0xf0a868], [.082, 0, 0xffc890]]);
  const shell = turned([[-.03, 0, dark], [-.03, .0135, brass], [-.025, .0135, brass], [-.0225, .0112, dark], [-.02, .013, brass], [.03, .0128, brass], [.03, .0105, dark], [-.01, 0, dark]], 8);
  // The light it leaves behind it: a needle, white at the round and red where it ends.
  const streak = model(({ tri }) => {
    for (let k = 0; k < 4; k++) {
      const a = k * Math.PI / 2, b = a + Math.PI / 2, p = r => [Math.cos(r) * .015, Math.sin(r) * .015, -.06];
      tri(p(a), p(b), [0, 0, -1], [0xfff6d8, 0xffd98a, 0xff5a1e]);
    }
  });
  const haze = [0xc4c8d2, 0xaab0bc, 0xdcdfe6].map((c, n) => smokeModel(c, n)), snow = smokeModel(0xf4f9ff, 4);
  const chips = [0xffffff, 0xd6ecff, 0xa9d4f2].map(c => model(({ box }) => box(0, 0, 0, .035, .026, .05, c, c, c)));
  const fluff = [0xffac4e, 0xffd9a8, 0x33211c, 0xffc27a].map(c => model(({ box }) => { box(0, 0, 0, .012, .07, .012, c, c, c); box(.012, .01, .006, .01, .055, .01, c, c, c); }));
  const shells = [], fired = new Map(), flown = new Map();
  let steppedAt = 0, wispAt = 0;
  const any = k => (Math.random() - .5) * 2 * k;

  return {
    // The slide and the grip, at the same place as the frame.
    parts(drawItem, filmSource, at, time) {
      drawItem(filmSource(slide, time), at.x, at.y, at.z, at.yaw, at.pitch, 1, at.roll || 0, { animated: true });
      const [x, y, z] = gripPoint(at, [0, -BERETTA_LIFT, 0]);
      drawItem(filmSource(grip, time), x, y, z, at.yaw, at.pitch, 1, at.roll || 0, { animated: true });
    },
    // Fired: a bloom of gas forward and to the sides, the brass out to the right, and then a thread of smoke from the barrel.
    smoke(id, at, muzzle, shotAt, now, smokes, still) {
      const tip = gripPoint(at, [0, muzzle.y, muzzle.z + .02]), ahead = gripPoint(at, [0, muzzle.y, muzzle.z + 1.02]).map((v, i) => v - tip[i]);
      const right = gripPoint(at, [-1, 0, 0]).map((v, i) => v - [at.x, at.y, at.z][i]);
      const add = p => { if (smokes.length < 220) smokes.push(puff({ x: tip[0], y: tip[1], z: tip[2], floor: 0, spin: any(.8), model: haze[Math.floor(Math.random() * 3)], mist: 1 + Math.floor(Math.random() * 12), light: .5, thick: 6, ...p })); };
      if (shotAt > (fired.get(id) ?? -Infinity)) {
        const late = fired.has(id) || now - shotAt < 400;
        fired.set(id, shotAt);
        if (late) {
          for (let k = 0; k < (still ? 3 : 9); k++) {
            const fast = k < 6 ? 1.2 + Math.random() * 4.2 : .5, side = k < 6 ? .5 : 1.7;
            add({ vx: ahead[0] * fast + any(side), vy: ahead[1] * fast + any(side * .6) + .2, vz: ahead[2] * fast + any(side), born: now, size: .07 + Math.random() * .09, heat: .12 + Math.random() * .14, life: .9 + Math.random() * 1.5, rate: 1.2 + Math.random(), opacity: .8 });
          }
          const port = gripPoint(at, [0, .4, .08]);
          shells.push({ at: port, vel: right.map((v, i) => v * (1.9 + Math.random() * .8) + (i === 1 ? 2.5 + Math.random() * .6 : 0) - ahead[i] * .5), yaw: at.yaw, pitch: at.pitch, wy: any(16), wp: 14 + any(9), born: now, down: 0 });
          while (shells.length > 30) shells.shift();
        }
      }
      const since = now - shotAt;
      if (since > 110 && since < 3000 && now - wispAt > 38 && !still) {
        wispAt = now;
        const thin = 1 - since / 3000;
        add({ vx: ahead[0] * .05 + any(.03), vy: .16 + .12 * Math.random(), vz: ahead[2] * .05 + any(.03), born: now, size: .05 + .04 * Math.random(), heat: .1 + .06 * thin, life: 1.1 + thin, rate: .42, opacity: .45 + .5 * thin });
      }
    },
    // The brass falls, rings on the ice twice or so, and lies there a while.
    brass(draw, now) {
      const dt = clamp((now - steppedAt) / 1000, 0, .05);
      steppedAt = now;
      for (let i = shells.length - 1; i >= 0; i--) {
        const s = shells[i], age = now - s.born;
        if (age > 12000 || age < 0) { shells.splice(i, 1); continue; }
        if (s.down < 4) {
          s.vel[1] -= 9.8 * dt;
          for (let k = 0; k < 3; k++) s.at[k] += s.vel[k] * dt;
          s.yaw += s.wy * dt; s.pitch += s.wp * dt;
          if (s.at[1] < .014 && s.vel[1] < 0) {
            s.at[1] = .014; s.down++;
            s.vel = [s.vel[0] * .6, -s.vel[1] * .42, s.vel[2] * .6]; s.wy *= .7; s.wp *= -.45;
            if (s.vel[1] < .35) { s.down = 4; s.pitch = 0; }
          }
        }
        draw(shell, ...s.at, s.yaw, s.pitch, age > 11000 ? (12000 - age) / 1000 : 1);
      }
    },
    round(draw, b, at, now, volumes, smokes) {
      const fast = Math.hypot(b.vx, b.vy, b.vz) || 1, d = [b.vx / fast, b.vy / fast, b.vz / fast], yaw = Math.atan2(d[0], d[2]), pitch = -Math.asin(clamp(d[1], -1, 1));
      let f = flown.get(b.id);
      if (!f) flown.set(b.id, f = { from: { ...at }, puff: { ...at }, seen: now });
      f.seen = now;
      const gone = Math.hypot(at.x - f.from.x, at.y - f.from.y, at.z - f.from.z), long = Math.min(2.6, gone, fast * .034);
      draw(round, at.x, at.y, at.z, yaw, pitch, 1, now * .045);
      if (long > .05) {
        draw(streak, at.x, at.y, at.z, yaw, pitch, long, 0, false);
        const tail = [at.x - d[0] * long, at.y - d[1] * long, at.z - d[2] * long];
        volumes?.line([at.x, at.y, at.z], tail, .05, [1, .56, .2], .8);
        volumes?.glint([at.x, at.y, at.z], .16, [1, .78, .45], .7);
      }
      // (Warm air torn open: a dotted line of vapour that hangs, and drifts.)
      const step = Math.hypot(at.x - f.puff.x, at.y - f.puff.y, at.z - f.puff.z);
      if (step > .5) {
        const many = Math.min(4, Math.floor(step / .5));
        for (let k = 1; k <= many && smokes.length < 200; k++) {
          const t = k / many;
          smokes.push(puff({ x: f.puff.x + (at.x - f.puff.x) * t, y: f.puff.y + (at.y - f.puff.y) * t, z: f.puff.z + (at.z - f.puff.z) * t, vx: d[0] * .5 + any(.08), vy: d[1] * .5 + any(.08), vz: d[2] * .5 + any(.08), floor: 0, spin: any(.8), size: .045, heat: .01, life: .7, rate: .7, opacity: .45, born: now, model: haze[2], mist: 1 + k, light: .8, thick: 4.5 }));
        }
        f.puff = { ...at };
      }
      if (flown.size > 40) for (const [id, v] of flown) if (now - v.seen > 1000) flown.delete(id);
    },
    // Where a round is spent: chips of ice thrown back off the surface, and a breath of snow.
    struck(e, sparkles, smokes) {
      const { x, y, z } = e.at, n = e.n, born = performance.now();
      for (let k = 0; k < 16 && sparkles.length < 400; k++) sparkles.push({ x, y, z, vx: n.x * 3 + any(2), vy: n.y * (2 + Math.random() * 3.4) + any(.8), vz: n.z * 3 + any(2), spin: any(3), born, life: 380 + Math.random() * 420, model: chips[k % 3], fall: 9.8, flat: true });
      for (let k = 0; k < 5 && smokes.length < 220; k++) smokes.push(puff({ x, y: y + .05, z, vx: n.x * 1.4 + any(.6), vy: n.y * (1 + Math.random() * 1.6), vz: n.z * 1.4 + any(.6), floor: y - .05, spin: any(.8), size: .12 + Math.random() * .12, heat: .02, life: 1 + Math.random(), rate: 1.3, born, model: snow, mist: 1 + k, light: 1, thick: 3.4, opacity: .8 }));
    },
    // Raxbear's fur, after the rest of her has landed.
    fluff(at, dir, sparkles) {
      const born = performance.now();
      for (let k = 0; k < 70 && sparkles.length < 400; k++) sparkles.push({ x: at.x + any(.2), y: at.y + .25 + any(.15), z: at.z + any(.2), vx: dir.x * 1.3 * Math.random() + any(1.3), vy: .7 + Math.random() * 1.5, vz: dir.z * 1.3 * Math.random() + any(1.3), spin: any(2.4), born, life: 1500 + Math.random() * 1900, model: fluff[k % 4], fall: 1.15 });
    },
  };
}
