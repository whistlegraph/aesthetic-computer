// ✖️ Times Tower as the picture draws it (times.mjs): the tramps near the body,
// the answers written flat on their pads to be read from overhead, the cloth
// going down under whoever is on it, the shadow of where a flight will land,
// and the words at the top of the glass. The camera never turns (times.mjs
// operator), so +x is always right on the screen and -z is always up it.
import { COURT, centre, level, padAt, pads, floorOf, place, landing } from './times.mjs';
import { CFG } from './world.mjs';
import { textGlyphs } from './paint.mjs';

const EYE = CFG.eyeHeight;
// The kit's inks (roblox/titles/kit/Ink.luau): mint, blue and pink for the three pads, gold for the way on.
export const INK = Object.freeze({ mint: 0x64ffe0, blue: 0x8cc8ff, pink: 0xff60b5, gold: 0xffea68, net: 0x161b2a, rim: 0x0b0e17, paper: 0xfdfbf4, wrong: 0xff4a4a });
const PADS = [INK.mint, INK.blue, INK.pink];
// A floor's own colour on its rims, round the wheel as the tower climbs.
const FLOORS = [0xff6b6b, 0xff9f43, 0xffd93d, 0xb8e24a, 0x4ade80, 0x2dd4bf, 0x38bdf8, 0x6b8cff, 0x9b7bff, 0xd16bff, 0xff6bd6, 0xff6b9d];
const floorInk = id => id > 0 ? FLOORS[(floorOf(id) - 1) % FLOORS.length] : INK.gold;
const dim = (ink, k) => ((ink >> 16 & 255) * k | 0) << 16 | ((ink >> 8 & 255) * k | 0) << 8 | ((ink & 255) * k | 0);
const SEGMENTS = 28;

// A round patch lying on the cloth: a fan from its middle, each corner at the cloth's own height there.
function disc(tri, x, z, r, ink, h, lift, segments = SEGMENTS) {
  const middle = [x, h(x, z) + lift, z];
  let last = null;
  for (let k = 0; k <= segments; k++) {
    const a = k / segments * 2 * Math.PI, px = x + Math.cos(a) * r, pz = z + Math.sin(a) * r, at = [px, h(px, pz) + lift, pz];
    if (last) tri(middle, last, at, ink);
    last = at;
  }
}
// A band between two radii, flat or on the cloth.
function band(quad, x, z, inner, outer, ink, h, lift, segments = SEGMENTS) {
  let a0 = null, b0 = null;
  for (let k = 0; k <= segments; k++) {
    const a = k / segments * 2 * Math.PI, c = Math.cos(a), s = Math.sin(a);
    const a1 = [x + c * inner, h(x + c * inner, z + s * inner) + lift, z + s * inner], b1 = [x + c * outer, h(x + c * outer, z + s * outer) + lift, z + s * outer];
    if (a0) quad(a0, b0, b1, a1, ink);
    a0 = a1; b0 = b1;
  }
}
// Words lying flat, read from overhead: across the screen is +x, up it is -z.
function flat(quad, words, x, z, unit, ink, h, lift) {
  const string = String(words).replaceAll('×', 'x');
  let left = x - (string.length * 6 - 1) * unit / 2;
  for (const letter of string) {
    for (const face of textGlyphs[letter] || textGlyphs['?']) {
      const x0 = left + face.left * unit, x1 = left + face.right * unit, z0 = z - (face.y + face.h + 4) * unit, z1 = z - (face.y + 4) * unit;
      quad([x0, h(x0, z0) + lift, z0], [x1, h(x1, z0) + lift, z0], [x1, h(x1, z1) + lift, z1], [x0, h(x0, z1) + lift, z1], ink);
    }
    left += 6 * unit;
  }
}
const level0 = () => 0;
// How big a number can be written on a pad and still fit it.
const padUnit = n => Math.min(0.42, COURT.pad * 1.55 / (String(n).length * 6 - 1));

// A beam from a to b ([x, y, z]), `wide` across and `deep` down.
function beam(quad, a, b, wide, deep, ink) {
  const dx = b[0] - a[0], dz = b[2] - a[2], far = Math.hypot(dx, dz) || 1, px = -dz / far * wide / 2, pz = dx / far * wide / 2;
  const at = (p, side, drop) => [p[0] + px * side, p[1] - drop, p[2] + pz * side];
  quad(at(a, 1, 0), at(b, 1, 0), at(b, -1, 0), at(a, -1, 0), ink);
  quad(at(a, 1, deep), at(b, 1, deep), at(b, -1, deep), at(a, -1, deep), dim(ink, 0.6));
  for (const side of [1, -1]) quad(at(a, side, 0), at(b, side, 0), at(b, side, deep), at(a, side, deep), dim(ink, 0.78));
}
// The frame of a tramp, built round the origin: the rim, its skirt, and the beam up to the next rim.
// (Nothing stands over a cloth: from overhead a post down the middle of the tower hid the sums.)
function frame(build, id) {
  const ink = floorInk(id);
  build.band(0, 0, COURT.net, COURT.net + 0.55, ink, level0, 0.02);
  build.band(0, 0, COURT.net + 0.55, COURT.net + 0.75, INK.rim, level0, -0.25);
  // The start stands on the ice, to be walked on to: a skirt from its rim down to the ground.
  if (id === 0) for (let k = 0, r = COURT.net + 0.65; k < SEGMENTS; k++) {
    const a = k / SEGMENTS * 2 * Math.PI, b = (k + 1) / SEGMENTS * 2 * Math.PI;
    build.quad([Math.cos(a) * r, -0.05, Math.sin(a) * r], [Math.cos(b) * r, -0.05, Math.sin(b) * r], [Math.cos(b) * r, -COURT.top, Math.sin(b) * r], [Math.cos(a) * r, -COURT.top, Math.sin(a) * r], dim(ink, k % 2 ? 0.5 : 0.62));
  }
  if (id >= COURT.length) return;
  const a = centre(id), b = centre(id + 1), dx = b.x - a.x, dz = b.z - a.z, far = Math.hypot(dx, dz), edge = COURT.net + 0.6;
  beam(build.quad, [dx / far * edge, -0.1, dz / far * edge], [dx / far * (far - edge), COURT.rise - 0.1, dz / far * (far - edge)], 0.7, 0.5, 0x2a3146);
}
// A tramp's cloth and pads. `asked` (the sum and its answers) is written on the one the body is bound for;
// `hit` colours the pad that was landed on.
function cloth(build, id, c, h, asked, hit) {
  build.band(c.x, c.z, 0, COURT.net, INK.net, h, 0);
  for (let pad = 1; pad <= pads(id); pad++) {
    const at = padAt(id, pad), answer = asked?.answers[pad - 1];
    const ink = id === 0 ? INK.gold : hit?.pad === pad ? hit.ink : asked ? PADS[pad - 1] : dim(PADS[pad - 1], 0.42);
    build.disc(at.x, at.z, COURT.pad, ink, h, 0.06);
    // (2026-12-28, @jeffrey: "i dont like the 'go' i think it should be a 'x' for multiplication")
    if (id === 0) flat(build.quad, 'x', at.x, at.z, 0.62, INK.rim, h, 0.11);
    else if (answer !== undefined) flat(build.quad, answer, at.x, at.z, padUnit(answer), INK.rim, h, 0.11);
  }
  if (asked && id > 0) flat(build.quad, asked.line, c.x, c.z, 0.2, INK.paper, h, 0.07);
  // (2026-12-28, @jeffrey: "the whole starting tramp can say 'rax.ac'": across it, up the screen from its pad)
  if (id === 0) flat(build.quad, 'rax.ac', c.x - 0.9, c.z - 3.1, 0.3, INK.paper, h, 0.07);
}

// `model`: the picture's own (paint.mjs). → what view.mjs calls each frame.
export function createTimesView(model) {
  const frames = new Map(), still = new Map(), keeps = [{}, {}, {}, {}], markKeep = {};
  // A cloth that is carried down is made of rings a metre wide, pads and all: a pad that was one flat fan cut
  // through the hollow under it. Both then keep within a few centimetres of the same round dip.
  const rings = (quad, x, z, inner, outer, ink, h, lift) => {
    const n = Math.ceil((outer - inner) / 0.9), segments = outer > 4 ? 44 : 20;
    for (let k = 0; k < n; k++) band(quad, x, z, inner + (outer - inner) * k / n, inner + (outer - inner) * (k + 1) / n, ink, h, lift, segments);
  };
  const builder = ({ tri, quad, box }) => ({
    quad, box,
    disc: (x, z, r, ink, h, lift) => h.dips ? rings(quad, x, z, 0, r, ink, h, lift) : disc(tri, x, z, r, ink, h, lift),
    band: (x, z, inner, outer, ink, h, lift) => h.dips ? rings(quad, x, z, inner, outer, ink, h, lift) : band(quad, x, z, inner, outer, ink, h, lift),
  });
  const frameOf = id => {
    if (!frames.has(id)) frames.set(id, model(b => frame(builder(b), id)));
    return frames.get(id);
  };
  // A tramp nobody is on and nobody is bound for: made once, round its own middle.
  const stillOf = id => {
    const key = Math.min(id, 3); // (the start, the two with two pads, and all the rest)
    if (!still.has(key)) still.set(key, model(b => cloth(builder(b), key, { ...centre(key), y: 0 }, level0, null, null)));
    return still.get(key);
  };
  return {
    // The tower round `me` (the body the picture follows), or all of it for someone looking on. `to`: the place a touch asks for.
    world(draw, { me, players = [], to = null }) {
      const t = me?.times || { n: -1 }, watching = !me?.times;
      const feet = watching ? 0 : me.y - EYE, near = Math.max(0, Math.min(COURT.length, Math.round((feet - COURT.top) / COURT.rise)));
      // Everyone on a cloth carries it down where they stand.
      const dips = [];
      for (const p of watching ? players : [me, ...players]) {
        const press = p?.alive !== false && p?.times?.press;
        if (press) dips.push({ id: press.id, x: p.x, z: p.z, deep: Math.max(0, level(press.id) - (p.y - EYE)) });
      }
      let kept = 0;
      for (let id = watching ? 0 : Math.max(0, near - 13); id <= (watching ? COURT.length : Math.min(COURT.length, Math.max(near, t.n) + 7)); id++) {
        const c = centre(id), own = dips.filter(d => d.id === id), bound = id === t.n && id > 0 && t.ask;
        draw(frameOf(id), c.x, c.y, c.z);
        if (!own.length && !bound && id !== t.press?.id) {
          // (pads sit the same way on every tramp, so one still cloth serves them all)
          const made = stillOf(id), at = centre(Math.min(id, 3));
          draw(made, c.x - at.x, c.y, c.z - at.z);
          continue;
        }
        // The cloth's height at a point: down where a body stands, round and smooth about it, and held at the rim.
        const h = (x, z) => {
          let low = 0;
          const r2 = ((x - c.x) ** 2 + (z - c.z) ** 2) / (COURT.net * COURT.net);
          for (const d of own) {
            const b2 = Math.min(0.9, ((d.x - c.x) ** 2 + (d.z - c.z) ** 2) / (COURT.net * COURT.net));
            const w = Math.max(0, 1 - ((x - d.x) ** 2 + (z - d.z) ** 2) / 42);
            low = Math.min(low, -d.deep * w * w * Math.max(0, 1 - r2) / (1 - b2));
          }
          return c.y + low;
        };
        h.dips = own.length > 0;
        const said = t.said, landed = id === t.press?.id && t.press.pad > 0 && id > 0
          ? { pad: t.press.pad, ink: said?.kind === 'miss' ? INK.wrong : said?.kind === 'right' || said?.kind === 'finish' ? INK.paper : PADS[t.press.pad - 1] } : null;
        draw(model(b => cloth(builder(b), id, c, h, bound || null, landed), undefined, keeps[kept++ % keeps.length]));
      }
      // 🎯 Where this flight comes down: gold on a pad, white on the net, red over the edge.
      if (!watching && !t.press && t.fall == null && me.alive !== false) {
        const spot = landing(me, to), ink = !spot.good ? INK.wrong : spot.pad ? INK.gold : INK.paper;
        const size = 0.5 + Math.min(1.2, spot.left * 0.9); // (it closes as the landing nears)
        draw(model(b => {
          const made = builder(b), flatAt = () => spot.y;
          made.band(spot.x, spot.z, size, size + 0.16, ink, level0, spot.y + 0.1);
          made.disc(spot.x, spot.z, 0.16, ink, flatAt, 0.1);
          if (to) { made.band(to[0], to[1], 0.3, 0.38, INK.paper, level0, level(t.n) + 0.12); }
        }, undefined, markKeep));
      }
    },
    // The words at the top of the glass. → { sum, under, lesson, typed } (each a string or null) and the lesson's ink
    words({ me, typed = '' }) {
      const t = me?.times;
      if (!t) return null;
      const said = t.said, show = line => line.replaceAll('×', ' x ');
      // 💥 Out on a wrong pad: the sum they missed, with its answer, while the lens closes on what is left of them.
      if (me.alive === false && said?.kind === 'miss')
        return { sum: show(said.line) + ' = ' + said.sum, under: '', lesson: null, typed: null, ink: INK.pink };
      const sum = t.n > 0 && t.ask ? show(t.ask.line) : said?.kind === 'finish' ? 'the top!' : 'times tower';
      const under = t.n > 0 ? [place(t.n).replace('×', 'x').replace(/\s+/, ' - '), t.streak > 1 && t.streak + ' in a row'].filter(Boolean).join('   ')
        : t.count > 0 ? t.count + (t.count === 1 ? ' bounce' : ' bounces') + ' - land on x' : 'land on x';
      const lesson = said?.kind === 'miss' ? show(said.line) + ' = ' + said.sum : said?.kind === 'fell' ? 'over the edge' : said?.kind === 'again' && !t.press ? null
        : said?.kind === 'finish' ? t.right + ' right - best run ' + t.best : null;
      return { sum, under, lesson, typed: typed || null, ink: said?.kind === 'finish' ? INK.gold : INK.pink };
    },
  };
}
