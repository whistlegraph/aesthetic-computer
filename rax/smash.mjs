// 💥 Smash: what a blast does to the things round it, and what that sounds like.
// Nothing here is a recording or a shaped noise. A scene of things is loaded by
// a blast; what is too weak breaks, what is loose is thrown; every piece flies,
// lands, bounces and may break what it hits; every collision rings the two
// things that met; and the place itself answers, by rays cast off its boxes.
//
//   load     the blast at a thing's distance: its peak, and the push it gives
//            (Kinney & Graham's fits, or a law handed in). Face-on, a wall
//            feels the reflected pressure, twice the peak and more.
//   break    a plate breaks when that pressure bends it past its strength:
//            p = σ·h² / (0.287·a²), a plate held at its edges. This puts a
//            4 mm window at 2 kPa, 12 mm plywood at 15, a brick wall at 35
//            and 20 cm of concrete at 140, which is what the damage tables say.
//   pieces   how big they are is Grady's law: the faster a thing is pulled
//            apart the smaller its pieces, s = (√24·K / (ρ·c·ε̇))^⅔. Their
//            sizes are spread as broken things' are (exponential).
//   flight   each piece is a small body with gravity and drag. It meets the
//            ground, the scene's boxes and the things still standing, loses
//            speed by what the two are made of, and leaves at an angle its
//            own rough shape decides. A bottle that lands hard breaks there;
//            a brick through a window breaks the window.
//   ring     a struck body sounds at its own modes: a free plate's for a
//            shard or a pane, a bar's for a splinter, a solid's for a brick,
//            a great many for a drum or a sheet. How long the two touch
//            (Hertz) decides which modes are reached: glass on concrete
//            touches for 80 µs and rings to the top; anything on dirt takes a
//            millisecond and only thuds. Loudness is the mode's motion times
//            the area that moves, in pascals at the listener.
//   settle   a flat piece does not land once: it comes down on a corner, falls flat and rattles to rest, each
//            touch sooner and lighter than the last. Pieces meet each other in the air and in the heap. A
//            disc (a hubcap, a lid) wobbles round its rim faster and faster until it stops (Euler's disk).
//            What the blast only loosened lets go later and comes down on what is already there.
//   air      three things that are air and not a blow. A piece going fast sheds eddies off its edges: a
//            whoosh at a fifth of its speed over its width, louder as the cube of its speed. Every break
//            also throws dust and chips, and the charge throws gravel out of the ground: too many grains
//            to count, each landing a tick, together a hiss that goes on while they rain down. And what
//            holds gas under pressure (a tyre, a spray can, a cylinder) vents when it is holed: a jet, as
//            loud as the eighth power of its speed (Lighthill), sinking as the pressure runs out.
//   chains   a thing may itself be explosive (`explodes`): set off by a blast that reaches it hard enough, by
//            a blow, or by a fuse that runs out at a set time. Each one that goes is a blast of its own: it
//            breaks what was still standing and throws again what had already landed.
//   the mic  may be a thing in the scene too, thrown like the rest: where it went is given back, step by step.
//   place    rays leave the source, bounce off the ground and the boxes
//            losing what each surface soaks up, and those that pass the
//            listener are the echoes: when, how strong, from which side.
//
// Boxes are rax's ({ xMin, xMax, yMin, yMax, zMin, zMax }, world.mjs), x east,
// y up, z north, metres, so a scene can be a room of the world. Nothing here
// touches the page or the network: `smash` and `echoes` are plain sums that
// run under node (pop/lib/explosion.mjs renders them) and could run a tick at
// a time in the world. `voices` gives a collision as frequencies, levels and
// decays, which is what a page's oscillators would be handed.

export const AIR = { rho: 1.204, c: 343.2, P0: 101_325 };
const G = 9.81;
const rng = (seed) => () => { seed = (seed + 0x6d2b79f5) | 0; let t = Math.imul(seed ^ (seed >>> 15), 1 | seed); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
const clamp = (v, lo, hi) => Math.min(hi, Math.max(lo, v));

// ── what things are made of ───────────────────────────────────────────
// rho kg/m³ · E stiffness, Pa · nu · strength: what bending breaks it, Pa · K: fracture toughness, Pa√m ·
// loss: how fast it stops ringing · bounce: speed kept in a collision with itself · grip: friction ·
// soak: share of sound a surface of it takes · brittle: it breaks (the rest bend and are thrown whole).
export const MATERIALS = {
  glass: { rho: 2500, E: 70e9, nu: .22, strength: 40e6, K: .75e6, loss: .004, bounce: .45, grip: .4, soak: .04, brittle: true },
  ceramic: { rho: 2300, E: 60e9, nu: .2, strength: 30e6, K: 1e6, loss: .004, bounce: .35, grip: .5, soak: .03, brittle: true },
  wood: { rho: 550, E: 10e9, nu: .3, strength: 40e6, K: 1.5e6, loss: .018, bounce: .45, grip: .5, soak: .1, brittle: true },
  brick: { rho: 1900, E: 15e9, nu: .2, strength: 1.2e6, K: .8e6, loss: .03, bounce: .25, grip: .7, soak: .04, brittle: true },
  concrete: { rho: 2400, E: 30e9, nu: .2, strength: 4e6, K: 1e6, loss: .025, bounce: .3, grip: .7, soak: .03, brittle: true },
  steel: { rho: 7800, E: 200e9, nu: .3, strength: 250e6, K: 50e6, loss: .003, bounce: .5, grip: .4, soak: .03, brittle: false },
  asphalt: { rho: 2300, E: 15e9, nu: .35, strength: 3e6, K: 1e6, loss: .2, bounce: .3, grip: .8, soak: .06, brittle: false },
  // a body's (gore.mjs gibs): flesh does not ring, it slaps; bone knocks
  flesh: { rho: 1050, E: 2e5, nu: .49, strength: 2e5, K: 2e3, loss: 1, bounce: .2, grip: .9, soak: .5, brittle: false },
  bone: { rho: 1900, E: 18e9, nu: .3, strength: 150e6, K: 4e6, loss: .03, bounce: .35, grip: .5, soak: .1, brittle: true },
  rubber: { rho: 1100, E: 5e7, nu: .49, strength: 15e6, K: 2e6, loss: .3, bounce: .6, grip: .9, soak: .1, brittle: false },
  dirt: { rho: 1600, E: 30e6, nu: .3, strength: 1e5, K: 1e4, loss: 1, bounce: .12, grip: .8, soak: .35, brittle: false },
  grass: { rho: 1400, E: 15e6, nu: .3, strength: 1e5, K: 1e4, loss: 1, bounce: .08, grip: .9, soak: .55, brittle: false },
};

// ── the blast, as a law ───────────────────────────────────────────────
// Kinney & Graham (1985): peak overpressure and positive phase of `kg` of TNT at `metres`; the push is the
// area under a Friedlander wave whose decay is Lam, Mendis & Ngo's fit (2004). Returns pascals, Pa·s, seconds.
export function kinneyGraham(kg, metres) {
  const w = Math.cbrt(kg), z = Math.max(.2, metres / w);
  const peak = AIR.P0 * 808 * (1 + (z / 4.5) ** 2) / Math.sqrt((1 + (z / .048) ** 2) * (1 + (z / .32) ** 2) * (1 + (z / 1.35) ** 2));
  const positive = w * .98 * (1 + (z / .54) ** 10) / ((1 + (z / .02) ** 3) * (1 + (z / .74) ** 6) * Math.sqrt(1 + (z / 6.9) ** 2));
  const b = 5.2777 * z ** -1.1975;
  return { peak, positive, impulse: peak * positive * (1 / b - (1 - Math.exp(-b)) / (b * b)), arrival: metres / AIR.c };
}
// Head-on, a surface stops the wave and feels more than it: twice the peak for a weak one, up to eight times.
export const reflected = (peak) => 2 * peak * (7 * AIR.P0 + 4 * peak) / (7 * AIR.P0 + peak);

// ── a thing ───────────────────────────────────────────────────────────
// { name, material, shape, at: [x, y, z] (its centre), size: [east, up, north], thick?, fixed? }
//   plate  a pane, a panel, a sheet, a wall: its thin way is `thick` or its smallest size
//   block  a solid: a brick, a kerb stone, a log
//   shell  hollow, its skin `thick`: a crate, a drum, a bottle, a car
// fixed: held where it is (a pane in its frame, a fence). Loose things are thrown.
const boxOf = (t) => ({ xMin: t.at[0] - t.size[0] / 2, xMax: t.at[0] + t.size[0] / 2, yMin: t.at[1] - t.size[1] / 2, yMax: t.at[1] + t.size[1] / 2, zMin: t.at[2] - t.size[2] / 2, zMax: t.at[2] + t.size[2] / 2 });
function measure(t) {
  const [a, b, c] = [...t.size].sort((p, q) => q - p), M = MATERIALS[t.material];
  if (!M) throw new Error(`smash: no material "${t.material}"`);
  const h = t.thick ?? c, skin = 2 * (a * b + a * c + b * c);
  const mass = t.shape === "block" ? M.rho * a * b * c : t.shape === "shell" ? M.rho * skin * h : M.rho * a * b * h;
  // span: the shorter way across its biggest face, which is what bends
  return { long: a, span: b, h, face: a * b, skin: t.shape === "shell" ? skin : a * b, mass, M };
}
// what pressure breaks it, and what blow
const breaksAt = (t, d) => (t.shape === "block" ? 10 * d.M.strength : d.M.strength * d.h * d.h / (.287 * d.span * d.span));
const blowBreaks = (d) => .25 * (d.M.strength / 40e6) * (d.h / .004) ** 2 * (d.M.K / .75e6);     // N·s: a 4 mm pane goes at a quarter (a 50 g stone at 5 m/s)

// ── the modes of a body ───────────────────────────────────────────────
// A free plate's first ten (λ² of a square one), a free bar's first five, a solid's, and for a shell forty
// drawn from the hundreds it has. Each body's are drawn once and kept, so it sounds the same each time it lands.
const PLATE = [13.47, 19.6, 24.27, 34.8, 61.09, 63.69, 69.27, 77.6, 105.5, 117.1], BAR = [22.37, 61.67, 120.9, 199.9, 298.6], SOLID = [1, 1.38, 1.81, 2.3, 2.9, 3.6];
function modesOf(body, rand) {
  if (body.modes) return body.modes;
  const M = MATERIALS[body.material], bend = Math.sqrt(M.E / (12 * M.rho * (1 - M.nu * M.nu))), out = [];
  // a whole thing is held, joined, painted or full of something: it stops ringing four times sooner than a bare piece of it
  const loss = M.loss * (body.whole ? 4 : 1);
  const add = (f, level) => { if (f > 35 && f < 17000) out.push({ f, level, tau: 1 / (Math.PI * f * loss * (1 + f / 6000)), reach: .3 + rand() }); };
  if (body.shape === "shell") {
    // so many modes a hertz that only a sample is sung: evenly up the scale from its lowest
    const density = body.area * Math.sqrt(3 * M.rho * (1 - M.nu * M.nu) / M.E) / body.h, low = clamp(3 / density, 45, 400);
    for (let k = 0; k < 40; k++) add(low * (9000 / low) ** ((k + rand()) / 40), 1);
  } else if (body.shape === "plate" && body.long / body.wide > 3.5) BAR.forEach((l, k) => add(l / (2 * Math.PI) * body.h / body.long ** 2 * bend * (.92 + .16 * rand()), 1 / (1 + .4 * k)));
  else if (body.shape === "plate") PLATE.forEach((l, k) => add(l / (2 * Math.PI) * body.h / (body.long * body.wide) * bend * (.88 + .24 * rand()), 1 / (1 + .25 * k)));
  else SOLID.forEach((r, k) => add(Math.sqrt(M.E / (2 * (1 + M.nu) * M.rho)) / (2 * body.long) * r * (.9 + .2 * rand()), 1 / (1 + .5 * k)));
  return (body.modes = out);
}

// ── the scene, loaded, broken and flown ───────────────────────────────
// scene: { ground: material, boxes: [box + { material }] (what stands whatever happens), things: [thing] }
// Returns the bodies made, and every sound-making moment in order:
//   { t, kind: "hit" | "snap" | "shake", at: [x, y, z], body, struck (a body index or −1), other (material met),
//     impulse (N·s), speed (m/s), touch (s the two were in contact) }
export function smash(scene, { kg = 5, charge = [0, .5, 0], blast = kinneyGraham, seed = 1, seconds = 6, dt = 1 / 360, most = 3000, perThing = null, mic = null } = {}) {
  perThing ??= clamp(Math.floor(.7 * most / scene.things.length), 14, 120);   // no thing takes the pieces another needs
  // the microphone, if it is to be thrown about: a recorder the size of a hand, a quarter of a kilogram
  const given = mic ? [...scene.things, { name: "microphone", material: "wood", shape: "block", at: [...mic], size: [.06, .15, .03] }] : scene.things, micThing = mic ? given.length - 1 : -1;
  const rand = rng(seed * 2654435761 >>> 0), things = given.map((t) => ({ ...t, d: measure(t), box: boxOf(t), standing: true }));
  const bodies = [], events = [], log = { broken: [], thrown: [], shaken: [], loosened: [], vented: [], setOff: [], hitBroken: [], landedBroken: [], settled: 0, met: 0 };
  const ground = MATERIALS[scene.ground ?? "dirt"], statics = (scene.boxes ?? []).map((b) => ({ box: b, M: MATERIALS[b.material ?? "concrete"], thing: -1 }));
  const unit = () => { const u = 2 * rand() - 1, a = 2 * Math.PI * rand(), s = Math.sqrt(1 - u * u); return [s * Math.cos(a), u, s * Math.sin(a)]; };
  // a standing thing is itself a body that can ring (a struck fence, a pane before it goes)
  const ringer = (ti) => { const t = things[ti]; return (t.ringer ??= bodies.push({ thing: ti, whole: true, still: true, material: t.material, shape: t.shape === "block" ? "block" : t.shape === "shell" ? "shell" : "plate", long: t.d.long, wide: t.d.span, h: t.d.h, area: t.d.skin, m: t.d.mass, p: [...t.at], v: [0, 0, 0], asleep: true, born: 0 }) - 1); };

  // one thing into pieces, leaving at `speed` along `way(p)` from time `t`
  function shatter(ti, t, speed, way, spread = .35) {
    const th = things[ti], d = th.d, M = d.M, rate = Math.max(speed, 1) / d.span, s0 = (Math.sqrt(24) * M.K / (M.rho * Math.sqrt(M.E / M.rho) * rate)) ** (2 / 3);
    th.standing = false;
    const room = Math.max(6, most - bodies.length), flat = th.shape !== "block";
    const s = flat ? clamp(s0, 1.5 * d.h, d.span / 2) : clamp(s0, d.span / 8, d.span / 1.5), whole = flat ? d.skin : th.size[0] * th.size[1] * th.size[2];
    // a pane makes thousands of pieces. As many as there is room for are flown, each at its true size
    // (so it rings at its true pitch) and each standing for its share of the rest, which add as noise does.
    const truly = Math.max(flat ? 4 : 2, whole / (flat ? s * s : s ** 3)), n = Math.round(Math.min(truly, room, flat ? perThing : perThing / 4));
    if (n < 1) return 0;
    // sizes run from twice Grady's down to an eighth of it, the same amount of stuff in each halving, so the
    // small are many: a piece half as wide stands for four times as many
    for (let k = 0; k < n; k++) {
      const q = 2 ** (1 - 4 * rand()), stands = Math.sqrt(truly / n) / (flat ? q : q ** 1.5) / 1.7, part = (flat ? s * s * q * q : (s * q) ** 3), p = [0, 1, 2].map((i) => th.at[i] + (rand() - .5) * th.size[i]), dir = way(p), kick = unit(), v0 = speed * (.4 + .9 * rand());
      let body;
      if (flat) { const stretch = 1 + 2.5 * rand() ** 2, long = Math.sqrt(part * stretch); body = { shape: "plate", long, wide: part / long, h: d.h, area: part, m: M.rho * part * d.h, r: Math.max(d.h, .3 * Math.sqrt(part)) }; }
      else { const long = Math.cbrt(part) * 1.25; body = { shape: "block", long, wide: long, h: long, area: long * long, m: M.rho * part, r: .5 * Math.cbrt(part) }; }
      p[1] = Math.max(p[1], body.r + .01);
      bodies.push({ ...body, stands, thing: ti, material: th.material, p, v: [0, 1, 2].map((i) => v0 * dir[i] + spread * speed * kick[i]), born: t, hits: 0 });
      // the break itself: each piece is let go still carrying a share of the strain it broke under
      events.push({ t, kind: "snap", at: [...p], body: bodies.length - 1, struck: -1, other: th.material, speed: Math.sqrt(2 * .02 * M.strength ** 2 / (2 * M.E) / M.rho), impulse: 0, touch: 0 });
    }
    // and the fine stuff: a twenty-fifth of it goes as dust and chips, half a millimetre to two and a half
    grit(Math.min(30, Math.max(0, most + 2500 - bodies.length)), .04 * d.mass, th.material, t, () => [0, 1, 2].map((i) => th.at[i] + (rand() - .5) * th.size[i]), (p) => { const w = way(p), k = unit(); return w.map((x, i) => (1.2 * x + .7 * k[i]) * speed * (.5 + rand())); }, [.0005, .0025], ti);
    return Math.round(truly);
  }
  // `count` grains followed out of `mass` of them, each standing for its share
  function grit(count, mass, material, t, from, velocity, [small, big], thing) {
    const M = MATERIALS[material];
    for (let k = 0; k < count; k++) {
      const r = small + (big - small) * rand() ** 2, m = M.rho * 4.19 * r ** 3, p = from();
      p[1] = Math.max(p[1], r + .01);
      bodies.push({ grain: true, shape: "block", long: 2 * r, wide: 2 * r, h: 2 * r, area: 4 * r * r, m, r, stands: Math.sqrt(Math.max(1, mass / m / count)), thing, material, p, v: velocity(p), born: t, hits: 0 });
    }
  }

  // what holds gas and was hit hard enough is holed: it starts to vent
  const vent = (t, when, at) => { if (!t.gas || t.vented) return; t.vented = true; const hole = .003 + .02 * rand() ** 2; events.push({ t: when, kind: "jet", at: [...at], body: -1, struck: -1, hole, bar: t.gas.bar, litres: t.gas.litres }); log.vented.push({ thing: t.name, at: +when.toFixed(2), holeMm: +(hole * 1e3).toFixed(1) }); };
  // what is explosive and has been set going waits here for its moment
  const pending = [], blasts = [];
  const light = (ti, when) => { const t = things[ti]; if (!t.explodes || t.lit || pending.length + blasts.length > 90) return; t.lit = true; pending.push({ t: when, thing: ti }); pending.sort((p, q) => p.t - q.t); };
  // A detonation: `kg` at `at`, at time `t0`. The blast reaches each thing still standing in turn and
  // breaks, throws or shakes it; it throws again every piece already loose; it throws gravel out of the
  // ground under it; and it may set off what else is explosive.
  function detonate(kg, at, t0) {
    const first = !blasts.length;
    blasts.push({ t: t0, at: [...at], kg });
    things.forEach((t, ti) => {
      if (!t.standing) return;
      const d = t.d, off = [0, 1, 2].map((i) => t.at[i] - at[i]), far = Math.max(.3, Math.hypot(...off)), load = blast(kg, far), felt = reflected(load.peak), push = load.impulse * felt / load.peak, when = t0 + load.arrival;
      const away = (p) => { const o = [p[0] - at[0], p[1] - at[1] + .25 * far, p[2] - at[2]], l = Math.hypot(...o) || 1; return o.map((x) => x / l); };   // outward, and a little up: the ground sends it back
      if (first) Object.assign(t, { far: +far.toFixed(1), breaksAtPa: Math.round(breaksAt(t, d)) });
      t.feltPa = Math.max(t.feltPa ?? 0, Math.round(felt));
      if (t.explodes && felt > (t.explodes.feels ?? 40e3)) light(ti, when + (t.explodes.fuse ?? .004 + .05 * rand()));
      if (t.gas && felt > 25e3) vent(t, when + .4 * rand(), t.at);
      if (d.M.brittle && felt > breaksAt(t, d)) {
        const speed = Math.min(80, t.shape === "block" ? push * d.face / d.mass : push / (d.M.rho * d.h)), n = shatter(ti, when, speed, away);
        log.broken.push({ thing: t.name, pieces: n, at: +when.toFixed(3), speed: +speed.toFixed(1), feltKPa: +(felt / 1e3).toFixed(1), breaksAtKPa: +(breaksAt(t, d) / 1e3).toFixed(1) });
      } else if (!t.fixed || (!d.M.brittle && felt > 3 * breaksAt(t, d))) {   // loose, or sheet metal torn off what held it
        const speed = Math.min(45, push * (t.shape === "plate" ? d.face : .6 * d.face) / d.mass), dir = away(t.at), i = ringer(ti);
        if (speed < .3 && !first) return;                                     // too far off to move: it stays where it is
        t.standing = false;
        Object.assign(bodies[i], { still: false, asleep: speed < .05, r: Math.max(.03, .45 * Math.cbrt(t.size[0] * t.size[1] * t.size[2])), v: dir.map((x) => x * speed), born: when, hits: 0 });
        bodies[i].p[1] = Math.max(bodies[i].p[1], bodies[i].r + .005);
        if (speed > .3) log.thrown.push({ thing: t.name, speed: +speed.toFixed(1) });
      } else if (t.shape !== "block") {
        // held and unbroken: the wave shakes it, slowly (only its low modes are reached)
        events.push({ t: when, kind: "shake", at: [...t.at], body: ringer(ti), struck: -1, other: "air", impulse: push * d.face, speed: 0, touch: load.positive });
        if (first) log.shaken.push(t.name);
        // loaded past a third of what breaks it, its fixings are done for: it lets go a while later
        if (!t.rooted && t.letsGo == null && felt > .33 * breaksAt(t, d)) { t.letsGo = when + .25 + 4.5 * rand() ** 1.6; log.loosened.push({ thing: t.name, at: +t.letsGo.toFixed(2) }); }
      }
    });
    // what is already loose is thrown again
    if (!first) for (const b of bodies) {
      if (b.still || b.gone || b.grain || b.born > t0) continue;
      const o = [b.p[0] - at[0], b.p[1] - at[1], b.p[2] - at[2]], far = Math.max(.3, Math.hypot(...o)), load = blast(kg, far), more = Math.min(40, load.impulse * reflected(load.peak) / load.peak * .5 * b.area / b.m);
      if (more < .4) continue;
      for (let i = 0; i < 3; i++) b.v[i] += more * (o[i] / far + (i === 1 ? .3 : 0));
      b.asleep = false; b.hits = 0; log.thrownAgain++;
    }
    // the ground under it: 25 kg a kilogram of charge, thrown up and out as gravel
    if (at[1] < 1.5) { const what = scene.ground ?? "dirt"; grit(first ? 280 : 40, 25 * kg, what === "grass" ? "dirt" : what, t0 + .002, () => [at[0] + (rand() - .5) * .4, .05, at[2] + (rand() - .5) * .4],
      () => { const a = 2 * Math.PI * rand(), up = (30 + 55 * rand()) * Math.PI / 180, v = (8 + 37 * rand() ** 1.5) * kg ** (1 / 6); return [v * Math.cos(up) * Math.cos(a), v * Math.sin(up), v * Math.cos(up) * Math.sin(a)]; }, [.002, .014], -1); }
  }
  log.thrownAgain = 0;
  detonate(kg, charge, 0);
  things.forEach((t, ti) => { if (t.explodes?.at != null) light(ti, t.explodes.at); });   // fuses already burning

  // flight: every loose body, step by step, against the ground, the boxes and what still stands
  const steps = Math.ceil(seconds / dt), went = mic ? new Float32Array(steps * 3) : null;
  for (let step = 0; step < steps; step++) {
    const now = step * dt;
    // what is due goes off, where it has got to, and its own case goes as pieces
    while (pending.length && pending[0].t <= now) {
      const ti = pending.shift().thing, t = things[ti], body = t.ringer != null ? bodies[t.ringer] : null, at = body && !body.still ? [...body.p] : [...t.at];
      if (body) body.gone = true;
      t.at = at; t.standing = false; shatter(ti, now, 30, unit, 1);
      log.setOff.push({ thing: t.name, at: +now.toFixed(2), kg: t.explodes.kg });
      detonate(t.explodes.kg, at, now);
    }
    if (went) { const b = things[micThing].ringer != null ? bodies[things[micThing].ringer] : null; went.set(b ? b.p : mic, step * 3); }
    things.forEach((t, ti) => { if (t.standing && t.letsGo <= now) { const i = ringer(ti); t.standing = false; Object.assign(bodies[i], { still: false, asleep: false, r: Math.max(.03, .3 * Math.cbrt(t.size[0] * t.size[1] * t.size[2]) + .1 * t.d.long), v: [.4 * (rand() - .5), 0, .4 * (rand() - .5)], born: now, hits: 0 }); } });
    const walls = [...statics, ...things.flatMap((t, ti) => (t.standing ? [{ box: t.box, M: t.d.M, thing: ti }] : []))];
    // pieces meeting pieces, every third step: those sharing a cell a third of a metre across, closing on each other
    if (step % 3 === 0) {
      const cells = new Map();
      for (let bi = 0; bi < bodies.length; bi++) { const b = bodies[bi]; if (b.asleep || b.still || b.gone || b.grain || b.born > now) continue; const key = Math.floor(b.p[0] * 3) * 73856093 ^ Math.floor(b.p[1] * 3) * 19349663 ^ Math.floor(b.p[2] * 3) * 83492791; const list = cells.get(key); if (list) list.push(bi); else cells.set(key, [bi]); }
      for (const list of cells.values()) for (let x = 0; x < list.length && x < 12; x++) for (let y = x + 1; y < list.length && y < 12; y++) {
        const a = bodies[list[x]], b = bodies[list[y]], o = [b.p[0] - a.p[0], b.p[1] - a.p[1], b.p[2] - a.p[2]], l = Math.hypot(...o); if (l > a.r + b.r || l < 1e-6) continue;
        const nn = o.map((q) => q / l), closing = (a.v[0] - b.v[0]) * nn[0] + (a.v[1] - b.v[1]) * nn[1] + (a.v[2] - b.v[2]) * nn[2]; if (closing < .25) continue;
        const Ma = MATERIALS[a.material], Mb = MATERIALS[b.material], keep = Math.sqrt(Ma.bounce * Mb.bounce), mu = a.m * b.m / (a.m + b.m), J = mu * (1 + keep) * closing;
        for (let i = 0; i < 3; i++) { a.v[i] -= J / a.m * nn[i]; b.v[i] += J / b.m * nn[i]; }
        const E = 1 / ((1 - Ma.nu ** 2) / Ma.E + (1 - Mb.nu ** 2) / Mb.E), lump = Math.min(mu, 64 * Ma.rho * a.h ** 3, 64 * Mb.rho * b.h ** 3);
        events.push({ t: now, kind: "hit", at: [...a.p], body: list[x], struck: list[y], other: b.material, impulse: J, speed: closing, touch: clamp(2.87 * (lump * lump / (Math.min(a.h, b.h) / 2 * E * E * closing)) ** .2, 2e-5, .01) });
        log.met++;
      }
    }
    for (let bi = 0; bi < bodies.length; bi++) {
      const b = bodies[bi];
      if (b.asleep || b.still || b.gone || b.born > now) continue;
      const M = MATERIALS[b.material], sp = Math.hypot(...b.v), drag = .5 * AIR.rho * (b.shape === "plate" ? .6 * b.area : Math.PI * b.r * b.r) * .9 / b.m;
      for (let i = 0; i < 3; i++) b.v[i] -= drag * sp * b.v[i] * dt;
      b.v[1] -= G * dt;
      for (let i = 0; i < 3; i++) b.p[i] += b.v[i] * dt;
      if (sp > 6 && step % 12 === 0) (b.track ??= []).push([now, b.p[0], b.p[1], b.p[2], sp]);   // where it was and how fast, for its whoosh
      // what it has run into: the ground, or the nearest point of a box
      let n = null, met = null, deep = 0;
      if (b.p[1] < b.r) { n = [0, 1, 0]; deep = b.r - b.p[1]; met = { M: ground, thing: -1 }; }
      for (const w of walls) {
        if (w.thing === b.thing && b.whole) continue;
        const c = [clamp(b.p[0], w.box.xMin, w.box.xMax), clamp(b.p[1], w.box.yMin, w.box.yMax), clamp(b.p[2], w.box.zMin, w.box.zMax)], o = [b.p[0] - c[0], b.p[1] - c[1], b.p[2] - c[2]], l = Math.hypot(...o);
        if (l >= b.r || b.r - l <= deep) continue;
        if (l < 1e-6) {                       // inside it: out by the nearest face
          const f = [[b.p[0] - w.box.xMin, [-1, 0, 0]], [w.box.xMax - b.p[0], [1, 0, 0]], [b.p[1] - w.box.yMin, [0, -1, 0]], [w.box.yMax - b.p[1], [0, 1, 0]], [b.p[2] - w.box.zMin, [0, 0, -1]], [w.box.zMax - b.p[2], [0, 0, 1]]].sort((p, q) => p[0] - q[0])[0];
          n = f[1]; deep = f[0] + b.r;
        } else { n = o.map((x) => x / l); deep = b.r - l; }
        met = w;
      }
      if (!n) continue;
      for (let i = 0; i < 3; i++) b.p[i] += n[i] * deep;
      const vn = b.v[0] * n[0] + b.v[1] * n[1] + b.v[2] * n[2];
      if (vn >= 0) continue;
      // a rough piece does not leave the way a ball would: the normal it met is its own corner's
      const k = unit(), rough = b.whole ? .12 : .3, m2 = [n[0] + rough * k[0], n[1] + rough * k[1], n[2] + rough * k[2]], ml = Math.hypot(...m2), nn = m2.map((x) => x / ml);
      const keep = clamp(Math.sqrt(M.bounce * met.M.bounce) * (1.1 - .04 * -vn) * (.7 + .5 * rand()), .03, .8), impulse = b.m * (1 + keep) * -vn;
      const vd = b.v[0] * nn[0] + b.v[1] * nn[1] + b.v[2] * nn[2], tan = [0, 1, 2].map((i) => b.v[i] - vd * nn[i]), tl = Math.hypot(...tan) || 1, slip = Math.max(0, 1 - Math.sqrt(M.grip * met.M.grip) * (1 + keep) * -vn / tl);
      if (vd < 0) for (let i = 0; i < 3; i++) b.v[i] = tan[i] * slip - keep * vd * nn[i];
      if (b.v[0] * n[0] + b.v[1] * n[1] + b.v[2] * n[2] < 0) for (let i = 0; i < 3; i++) b.v[i] -= 1.02 * (b.v[0] * n[0] + b.v[1] * n[1] + b.v[2] * n[2]) * n[i];
      b.hits++;
      if (-vn > .18) {
        // how long they touch (Hertz): the softer of the two, the mass, the corner, the speed
        const E = 1 / ((1 - M.nu ** 2) / M.E + (1 - met.M.nu ** 2) / met.M.E), corner = b.shape === "plate" ? b.h / 2 : b.r / 3;
        // a thin piece does not stop all at once: only the patch round the corner that lands takes part (Zener),
        // some eight thicknesses across, so the touch is far shorter than its whole mass would make it
        const lump = b.shape === "block" ? b.m : Math.min(b.m, 64 * M.rho * b.h ** 3);
        const touch = clamp(2.87 * (lump * lump / (corner * E * E * -vn)) ** .2, 2e-5, .02), struck = met.thing >= 0 ? ringer(met.thing) : -1;
        const other = Object.keys(MATERIALS).find((key) => MATERIALS[key] === met.M);
        events.push({ t: now, kind: "hit", at: [...b.p], body: bi, struck, other, impulse, speed: -vn, touch });
        // a flat piece lands on a corner, falls flat and rattles to rest: more blows, each sooner and lighter,
        // its edge down and not its corner, so shorter and reaching higher
        if (b.shape !== "block" && b.long > 3 * b.h) for (let k = 1, at = now, gap = .5 * b.long / Math.max(-vn, .5) * (.4 + .6 * rand()), j = impulse; k <= 7 && j > .02 * impulse; k++) {
          at += gap; gap *= .45 + .3 * rand(); j *= .5 + .25 * rand();
          events.push({ t: at, kind: "hit", at: [...b.p], body: bi, struck, other, impulse: j, speed: j / (b.m * 1.5), touch: Math.max(2e-5, touch * (b.h / b.long) ** .2) });
        }
        // does the blow break what was struck, or the thing that struck?
        if (met.thing >= 0 && things[met.thing].standing && met.M.brittle && things[met.thing].shape !== "block" && impulse > blowBreaks(things[met.thing].d)) {
          const through = b.v.map((x) => -x), tl2 = Math.hypot(...through) || 1, made = shatter(met.thing, now, Math.min(6, .15 * sp + 1), () => [-n[0], -n[1] + .2, -n[2]], .6);
          log.hitBroken.push({ thing: things[met.thing].name, by: things[b.thing]?.name ?? "gravel", pieces: made, at: +now.toFixed(2) });
          for (let i = 0; i < 3; i++) b.v[i] = -through[i] / tl2 * .5 * sp;      // and goes on through
        }
        if (b.whole && impulse / b.m > 4) vent(things[b.thing], now, b.p);
        // a blow can set off what is explosive: the thing that landed, or the thing it landed on
        if (b.whole && things[b.thing].explodes && impulse / b.m > 5) light(b.thing, now + (things[b.thing].explodes.fuse ?? .002));
        if (met.thing >= 0 && things[met.thing].explodes && impulse > 3) light(met.thing, now + (things[met.thing].explodes.fuse ?? .002));
        if (b.whole && M.brittle && impulse > blowBreaks(things[b.thing].d) && things[b.thing].shape !== "block") {
          const out = [...b.v], ol = Math.hypot(...out) || 1; things[b.thing].at = [...b.p];
          const made = shatter(b.thing, now, Math.max(1, .6 * ol), () => out.map((x) => x / ol), .7);
          log.landedBroken.push({ thing: things[b.thing].name, pieces: made, at: +now.toFixed(2) });
          b.gone = true; continue;
        }
      }
      if ((Math.hypot(...b.v) < .25 && b.p[1] < b.r + .02) || b.hits > (b.grain ? 2 : 14)) {
        b.asleep = true;
        // a disc does not just stop: it wobbles round its rim, faster and faster as it lies down (Euler's disk:
        // the rate climbs as the time left to the −⅓), each turn of the rim a tap, until it is flat
        if (b.whole && things[b.thing].round) {
          const lasts = 6 * Math.sqrt(b.long / G) * (.5 + rand()), first = 2.5 * Math.sqrt(G / b.long), E = 1 / ((1 - M.nu ** 2) / M.E + (1 - met.M.nu ** 2) / met.M.E), other = Object.keys(MATERIALS).find((key) => MATERIALS[key] === met.M);
          for (let t = 0; t < lasts * .995;) { const u = t / lasts, rate = first * (1 - u) ** (-1 / 3), j = b.m * G / rate * .6 * Math.sqrt(1 - u); events.push({ t: now + t, kind: "hit", at: [...b.p], body: bi, struck: -1, other, impulse: j, speed: j / b.m, touch: clamp(2.87 * ((64 * M.rho * b.h ** 3) ** 2 / (b.h / 2 * E * E * Math.max(.02, j / b.m))) ** .2, 2e-5, .01) }); t += 1 / rate; }
          log.settled++;
        }
      }
    }
  }
  events.sort((a, b) => a.t - b.t);
  return { things, bodies, events, log, charge, kg, seconds, rand, blasts, micBody: mic ? things[micThing].ringer ?? -1 : -1, micPath: mic ? { dt, xyz: went } : null };
}

// ── the fire ──────────────────────────────────────────────────────────
// `fuel` kg of petrol, flung out by the charge and lit by it: a fireball 5.8·M^⅓ metres across that burns
// for 0.45·M^⅓ seconds and is full size a third of the way through (CCPS). The fuel is not one cloud but
// pockets of vapour of every size, from a few kilograms to a fifth of a milligram, the same mass in each
// tenfold step of size. A pocket lights when the flame gets to it: the front reaches the edge as the ball
// reaches full size, and the rich middle goes on lighting until the end as air is drawn in. A little is left
// burning on the ground for `linger` seconds. A pocket that lights swells to seven times the air it had
// mixed with (13 m³ a kilogram of fuel) in the time the flame takes to cross it, and that swelling is its
// sound: the air it pushes aside, ρ/(4πr) times how fast the swelling speeds up and slows. A big pocket is a
// whoomph, a small one a crack. As many are followed as `pockets`, each standing for its share of the rest.
// Returns moments for `hear`: { t, kind: "puff", at, swell (m³), takes (s), stands }.
export function burn({ fuel = 20, charge = [0, .5, 0], seed = 1, pockets = 4200, linger = 3.5 } = {}) {
  const rand = rng((seed * 9176 + 11) >>> 0), across = 5.8 * Math.cbrt(fuel), lasts = .45 * Math.cbrt(fuel), full = lasts / 3, R = across / 2;
  const lo = Math.log10(2e-7), hi = Math.log10(Math.max(2e-5, fuel / 8)), steps = Math.max(1, Math.round(hi - lo)), each = Math.floor(pockets / steps), events = [];
  for (let d = 0; d < steps; d++) for (let k = 0; k < each; k++) {
    const m = 10 ** (lo + (hi - lo) * (d + rand()) / steps), truly = fuel / steps / (10 ** (lo + (hi - lo) * (d + .5) / steps));
    const u = rand(), where = u < .62 ? "front" : u < .95 ? "middle" : "ground";
    // when and where it lights
    const out = Math.cbrt(rand()), t = where === "front" ? full * out ** 3 * (.7 + .6 * rand()) : where === "middle" ? full + (lasts - full) * rand() ** 1.5 : lasts * .5 + linger * -Math.log(1 - rand() * .97) / 3.5;
    const a = 2 * Math.PI * rand(), up = where === "ground" ? 0 : rand(), flat = Math.sqrt(1 - up * up), far = where === "ground" ? R * (.3 + 1.2 * rand()) : R * out * Math.min(1, t / full + .1) ** (1 / 3);
    const rise = where === "ground" ? .2 : charge[1] + far * up + (t > full ? .5 * Math.sqrt(9.81 * across) * (t - full) : 0);
    // how fast it burns: the flame is quick in the churn the charge left and slows as that dies down
    const speed = (where === "ground" ? 1.5 + 2.5 * rand() : 5 + 30 * Math.exp(-t / (.5 * full))) * (.6 + .8 * rand()), mixed = 13 * m, takes = Math.cbrt(mixed) / speed;
    events.push({ t, kind: "puff", at: [charge[0] + far * flat * Math.cos(a), rise, charge[2] + far * flat * Math.sin(a)], swell: 6 * mixed, takes, stands: Math.sqrt(Math.max(1, truly / each)), where });
  }
  events.sort((p, q) => p.t - q.t);
  return { events, across: +across.toFixed(1), lasts: +lasts.toFixed(2), megajoules: Math.round(fuel * 44), pockets: events.length, lastS: +events.at(-1).t.toFixed(2) };
}

// How long a body and what it lands on are in touch at `speed` (Hertz, on the patch Zener says takes part):
// the same sum the flight uses, for anything else that has a collision to sound (smash-sfx.mjs).
export function touchOf(body, other, speed) {
  const M = MATERIALS[body.material], O = MATERIALS[other], E = 1 / ((1 - M.nu ** 2) / M.E + (1 - O.nu ** 2) / O.E), corner = body.shape === "plate" ? body.h / 2 : body.r / 3;
  const lump = body.shape === "block" ? body.m : Math.min(body.m, 64 * M.rho * body.h ** 3);
  return clamp(2.87 * (lump * lump / (corner * E * E * Math.max(speed, .01))) ** .2, 2e-5, .02);
}

// ── a collision as sound ──────────────────────────────────────────────
// What one moment sets ringing, as heard `metres` away: [{ f (Hz), pa (peak pascals), tau (s) }], and for a
// collision its click: { pa, touch }. A mode gets what the blow's length lets it have (the spectrum of a
// half-sine of that length), moves as the impulse over its share of the mass, and is heard as that motion
// times the area moving, less for a body small against the wavelength.
const reachOf = (f, touch) => { const x = 2 * f * touch; return Math.abs(Math.abs(x - 1) < 1e-3 ? Math.PI / 4 : Math.cos(Math.PI * x / 2) / (1 - x * x)); };
export function voices(event, bodies, metres, rand) {
  const r = Math.max(.5, metres), out = { modes: [], click: null };
  const ring = (bi, share) => {
    const b = bodies[bi]; if (!b) return;
    // a surface cannot ring faster than a tenth of what would break or bend it for good: σ/(ρ·c)
    const M = MATERIALS[b.material], limit = .1 * M.strength / (M.rho * Math.sqrt(M.E / M.rho)), found = [];
    let ringing = 0;
    modesOf(b, rand).forEach((m, k) => {
      // a blow at a point reaches every mode; the blast's even push cancels over the higher ones
      const spread = event.kind === "shake" ? .4 / (1 + k) ** 2 : 1;
      const motion = Math.min(limit, event.kind === "snap" ? event.speed / Math.sqrt(1 + m.f / 3000) : event.impulse * share * spread / (b.m / 4) * reachOf(m.f, event.touch));
      found.push([m, motion]); ringing += .5 * (b.m / 4) * motion * motion;
    });
    // and all its modes together cannot ring with more than the blow had to give: a third of the energy
    // the two lost when they met (or, shaken by the blast, of what its push put into the whole thing)
    const had = event.kind === "hit" ? .5 * event.impulse * event.speed / 3 : event.kind === "shake" ? event.impulse ** 2 / (2 * b.m) / 3 : Infinity, fair = ringing > had ? Math.sqrt(had / ringing) : 1;
    for (const [m, motion] of found) {
      const w = 2 * Math.PI * m.f, kl = w * b.long / AIR.c, small = kl * kl / (1 + kl * kl);
      const pa = AIR.rho * w * motion * fair * m.level * m.reach * b.area * .3 * small / (4 * Math.PI * r) * (b.stands ?? 1);
      if (pa > 2e-4) out.modes.push({ f: m.f, pa, tau: m.tau });
    }
  };
  ring(event.body, 1);
  if (event.kind === "hit") {
    ring(event.struck, 1);
    // the click: the piece itself stopped short, pushing the air it was moving through
    const b = bodies[event.body];
    // (never more than ρ·c·Δv over its own face, which is all the air it can push however short the stop)
    out.click = { pa: (b.stands ?? 1) * Math.min(AIR.rho * b.r ** 3 * event.speed * Math.PI ** 2 / (2 * AIR.c * r * event.touch ** 2), AIR.rho * AIR.c * event.speed * b.r / (2 * r)), touch: event.touch };
  }
  return out;
}

// Every moment of a `smash`, summed for a listener: two ears, pascals, from time 0 (the detonation).
// Each sound leaves from where it happened, arrives after its distance and is quieter by it; the far ear
// hears it a quarter of a millisecond late and a little less.
// path: where the listener was, { dt, xyz } (a thrown microphone's `micPath`, or a swaying one's): each sound
// is then heard from where the microphone was when it happened, higher or lower as the two were closing or
// parting (Doppler), its own landings are heard from no distance at all, and the air it moves through
// blows across it: ½·ρ·U², a quarter of that as noise, up to a fifth of its speed over its two centimetres.
export function hear(result, { listener = [0, 1.6, -30], path = null, facing = null, sr = 48_000, seconds = result.seconds + 1.5 } = {}) {
  const here = (t) => { if (!path) return listener; const k = clamp(Math.floor(t / path.dt), 0, path.xyz.length / 3 - 1) * 3; return [path.xyz[k], path.xyz[k + 1], path.xyz[k + 2]]; };
  const going = (t) => { const a = here(t - .02), b = here(t + .02); return [(b[0] - a[0]) / .04, (b[1] - a[1]) / .04, (b[2] - a[2]) / .04]; };
  const n = Math.ceil(seconds * sr), L = new Float32Array(n), R = new Float32Array(n), { events, bodies, rand } = result;
  const f = facing ?? [result.charge[0] - listener[0], 0, result.charge[2] - listener[2]], fl = Math.hypot(f[0], f[2]) || 1, right = [f[2] / fl, 0, -f[0] / fl];
  // first how loud the loudest thing is, so that what is 70 dB under it need not be sung
  let voiced = 0, top = 0;
  for (let k = 0; k < events.length; k += 7) { const e = events[k]; if (e.kind === "puff") continue; const lp = here(e.t); for (const m of voices(e, bodies, Math.hypot(e.at[0] - lp[0], e.at[1] - lp[1], e.at[2] - lp[2]), rand).modes) top = Math.max(top, m.pa); }
  for (const e of events) {
    const lp = here(e.t), own = path && e.body >= 0 && e.body === result.micBody, o = [e.at[0] - lp[0], e.at[1] - lp[1], e.at[2] - lp[2]], far = own ? .1 : Math.hypot(...o), side = (o[0] * right[0] + o[2] * right[2]) / (far || 1);
    const i0 = Math.round((e.t + far / AIR.c) * sr), itd = Math.round(.000255 * side * sr), gl = Math.sqrt(1 - .6 * side), gr = Math.sqrt(1 + .6 * side), dl = i0 + Math.max(0, itd), dr = i0 + Math.max(0, -itd);
    if (e.kind === "jet") {
      // gas through a hole: sonic while the pressure is over 1.9 bar, slower after. Its power is Lighthill's,
      // 3e-5·ρ·U⁸·D²/c⁵ (more while it is choked, by the square of the pressure over what chokes it), its
      // pitch a third of its speed over the hole, and the pressure runs down as the gas leaves.
      const area = Math.PI * e.hole * e.hole / 4, empties = e.litres / 1e3 / (.58 * area * AIR.c), len = Math.min(n - dl, Math.ceil(Math.min(9, 4 * empties) * sr)), noise = rng((e.hole * 1e9) >>> 0);
      for (let i = 0, a1 = 0, a2 = 0, lo = 0; i < len; i++) {
        const bar = e.bar * Math.exp(-i / sr / empties), U = bar > .9 ? AIR.c : Math.sqrt(2 * bar * 1e5 / AIR.rho) * .78, power = 3e-5 * AIR.rho * U ** 8 * e.hole ** 2 / AIR.c ** 5 * (bar > .9 ? (bar / .9) ** 2 : 1);
        const peak = Math.min(.45 * sr, .3 * U / e.hole), a = 1 - Math.exp(-2 * Math.PI * peak / sr), b = 1 - Math.exp(-2 * Math.PI * .25 * peak / sr), x = noise() * 2 - 1;
        a1 += a * (x - a1); a2 += a * (a1 - a2); lo += b * (a2 - lo);
        const y = Math.sqrt(power * AIR.rho * AIR.c / (4 * Math.PI)) / Math.max(1, far) * (a2 - lo) / (.58 * Math.sqrt(a / 4)) * Math.min(1, i / 96);
        if (dl + i < n && dl + i >= 0) L[dl + i] += gl * y; if (dr + i < n && dr + i >= 0) R[dr + i] += gr * y;
      }
      voiced++; continue;
    }
    if (e.kind === "puff") {
      // a pocket of vapour lighting: it swells along the smoothest path there is (no jerk at either end), and
      // the pressure is how that swelling speeds up and then slows: a push and then a pull
      const len = Math.ceil(e.takes * sr); if (len < 3) continue;
      const pa = e.stands * AIR.rho * e.swell / (4 * Math.PI * Math.max(1, far) * e.takes * e.takes);
      for (let i = 0; i < len; i++) { const u = i / len, y = pa * (60 * u - 180 * u * u + 120 * u * u * u); if (dl + i < n && dl + i >= 0) L[dl + i] += gl * y; if (dr + i < n && dr + i >= 0) R[dr + i] += gr * y; }
      voiced++; continue;
    }
    const v = voices(e, bodies, far, rand);
    if (path && !own) { const u = going(e.t), shift = 1 + (u[0] * o[0] + u[1] * o[1] + u[2] * o[2]) / (far || 1) / AIR.c; for (const m of v.modes) m.f *= shift; }
    for (const m of v.modes) {
      // a two-pole resonator let ring from one kick
      const len = Math.min(n - i0, Math.ceil(Math.min(6 * m.tau, 2.5) * sr)); if (len < 2 || m.f > .45 * sr || m.pa < 3e-4 * top) continue;
      const w = 2 * Math.PI * m.f / sr, d = Math.exp(-1 / (m.tau * sr)), a1 = 2 * d * Math.cos(w), a2 = -d * d;
      let y1 = m.pa * Math.sin(w) * d, y2 = 0;
      for (let i = 0; i < len; i++) { const y = i ? a1 * y1 + a2 * y2 : y1; if (i) { y2 = y1; y1 = y; } if (dl + i < n && dl + i >= 0) L[dl + i] += gl * y; if (dr + i < n && dr + i >= 0) R[dr + i] += gr * y; }
      voiced++;
    }
    if (v.click) {
      // one cycle, as long as the touch; shorter than two samples it is one, at what a sample can carry
      const t = Math.max(v.click.touch, 1 / sr), len = Math.ceil(2 * t * sr) + 1, pa = v.click.pa * Math.min(1, (v.click.touch * sr / 2) ** 2);
      for (let i = 0; i < len; i++) { const u = i / (2 * t * sr), y = pa * Math.sin(2 * Math.PI * u) * Math.sin(Math.PI * u); if (dl + i < n && dl + i >= 0) L[dl + i] += gl * y; if (dr + i < n && dr + i >= 0) R[dr + i] += gr * y; }
    }
  }
  // the whoosh of each piece while it is going fast: eddies shed off its edge push on it, and it on the air,
  // at a fifth of its speed over its width; the pressure is 0.05·ρ·C·U³·l/(c·r), C about 0.3. It tumbles, so
  // the pitch is smeared: noise up to that pitch, not a tone.
  let whooshed = 0;
  if (result.whoosh !== false) for (const b of bodies) {
    if (!b.track || b.track.length < 2) continue;
    const noise = rng((b.m * 1e9 + b.track.length) >>> 0), width = b.shape === "plate" ? Math.sqrt(b.h * b.wide) : 2 * b.r;
    for (let k = 0, lp = 0, lp2 = 0; k + 1 < b.track.length; k++) {
      const [t0, x0, y0, z0, u0] = b.track[k], [t1, x1, y1, z1, u1] = b.track[k + 1], mp = here(t0), o = [x0 - mp[0], y0 - mp[1], z0 - mp[2]], far = Math.max(1, Math.hypot(...o)), side = (o[0] * right[0] + o[2] * right[2]) / far;
      const i0 = Math.round((t0 + far / AIR.c) * sr), len = Math.round((t1 - t0) * sr), gl = Math.sqrt(1 - .6 * side), gr = Math.sqrt(1 + .6 * side);
      for (let i = 0; i < len && i0 + i < n; i++) {
        const U = u0 + (u1 - u0) * i / len, a = 1 - Math.exp(-2 * Math.PI * Math.min(.4 * sr, .2 * U / width) / sr);
        lp += a * (noise() * 2 - 1 - lp); lp2 += a * (lp - lp2);
        const y = (b.stands ?? 1) * .05 * AIR.rho * .3 * U ** 3 * b.long / (AIR.c * far) * lp2 / (.58 * Math.sqrt(a / 4));
        if (i0 + i >= 0) { L[i0 + i] += gl * y; R[i0 + i] += gr * y; }
      }
    }
    whooshed++;
  }
  // the air across a moving microphone
  if (path) for (let i = 0, lpL = 0, lpR = 0, noise = rng(77); i < n; i++) {
    const U = Math.hypot(...going(i / sr)); if (U < .3) continue;
    const a = 1 - Math.exp(-2 * Math.PI * Math.min(.4 * sr, 10 * U) / sr), amp = .125 * AIR.rho * U * U / Math.sqrt(a / 2);
    lpL += a * (noise() * 2 - 1 - lpL); lpR += a * (noise() * 2 - 1 - lpR); L[i] += amp * lpL; R[i] += amp * lpR;
  }
  return { L, R, sr, voiced, whooshed };
}

// ── the place ─────────────────────────────────────────────────────────
// Rays from `source` in every direction. Each bounces off the ground and the boxes (the scene's, and the
// things standing), keeping what the surface does not soak up; a rough surface (`scatter` of the time)
// sends it anywhere. A ray that passes within `ear` metres of the listener after a bounce is an echo.
// Beyond the scene there is the country round it (`around`): houses, trees, hillsides, too many and too far
// to cast rays at. What they send back is a wash that starts a tenth of a second after the direct sound and
// dies away over `rings` seconds; `back` is all of it against the direct sound, in dB.
// Returned per sample of delay after the direct sound, against the direct sound as 1:
//   { L, R: Float32Array (the place's answer, to convolve with what arrives direct), arrivals, seconds,
//     decay: seconds for the echoes to fall 60 dB (by the slope of their first 30), bounced: mean bounces }
// An echo that has only ever mirrored keeps its sign; one that has been scattered has a random one.
function hitBox(o, d, box) {
  let near = 0, far = Infinity, axis = -1;
  for (let i = 0; i < 3; i++) {
    const lo = box[["xMin", "yMin", "zMin"][i]], hi = box[["xMax", "yMax", "zMax"][i]];
    if (Math.abs(d[i]) < 1e-9) { if (o[i] < lo || o[i] > hi) return null; continue; }
    const a = (lo - o[i]) / d[i], b = (hi - o[i]) / d[i], lo2 = Math.min(a, b), hi2 = Math.max(a, b);
    if (lo2 > near) { near = lo2; axis = i; }
    far = Math.min(far, hi2);
    if (near > far) return null;
  }
  return near > 1e-5 && axis >= 0 ? { t: near, axis } : null;
}
export const AROUND = { open: { back: -15, rings: 1.3 }, woods: { back: -8, rings: 1.9 }, town: { back: -6, rings: 2.6 }, city: { back: -3, rings: 3.2 }, valley: { back: -4, rings: 4.5 } };
export function echoes(scene, { source = [0, .5, 0], listener = [0, 1.6, -30], facing = null, rays = 150_000, seed = 1, around = AROUND[scene.around ?? "town"], seconds = Math.min(6, 1.3 * around.rings + .5), ear = 1.5, scatter = .25, sr = 48_000, most = 60 } = {}) {
  const rand = rng((seed * 40503 + 7) >>> 0), ground = MATERIALS[scene.ground ?? "dirt"];
  const boxes = [...(scene.boxes ?? []).map((b) => ({ box: b, soak: MATERIALS[b.material ?? "concrete"].soak })), ...(scene.things ?? []).filter((t) => Math.min(...t.size) * Math.max(...t.size) > .2 || t.size.reduce((a, b) => a * b) > .05).map((t) => ({ box: boxOf(t), soak: MATERIALS[t.material].soak }))];
  const direct = Math.hypot(source[0] - listener[0], source[1] - listener[1], source[2] - listener[2]), n = Math.ceil(seconds * sr), energy = new Float64Array(n), side = new Float64Array(n), loose = new Uint8Array(n);
  const f = facing ?? [source[0] - listener[0], 0, source[2] - listener[2]], fl = Math.hypot(f[0], f[2]) || 1, right = [f[2] / fl, 0, -f[0] / fl];
  let arrivals = 0, bounced = 0;
  for (let k = 0; k < rays; k++) {
    const u = 2 * rand() - 1, a = 2 * Math.PI * rand(), s = Math.sqrt(1 - u * u);
    let o = [...source], d = [s * Math.cos(a), u, s * Math.sin(a)], e = 1, path = 0, wild = false;
    for (let b = 0; b <= most && e > 1e-4 && path < direct + seconds * AIR.c; b++) {
      // the nearest thing in the way
      let t = d[1] < -1e-9 ? -o[1] / d[1] : Infinity, axis = 1, soak = ground.soak;
      for (const w of boxes) { const h = hitBox(o, d, w.box); if (h && h.t < t) { t = h.t; axis = h.axis; soak = w.soak; } }
      // does it pass the listener on the way?
      if (b > 0) {
        const lo = [listener[0] - o[0], listener[1] - o[1], listener[2] - o[2]], along = lo[0] * d[0] + lo[1] * d[1] + lo[2] * d[2];
        const miss = Math.hypot(lo[0] - along * d[0], lo[1] - along * d[1], lo[2] - along * d[2]);
        if (along > 0 && along < t && miss < ear) {
          // the ray missed the listener's ear by `miss`: the echo it stands for comes straight, a little further
          const i = Math.round((path + Math.hypot(along, miss) - direct) / AIR.c * sr);
          if (i > 0 && i < n) { const share = 4 * direct * direct * e / (rays * ear * ear); energy[i] += share; side[i] += share * -(d[0] * right[0] + d[2] * right[2]); if (wild) loose[i] = 1; arrivals++; bounced += b; }
        }
      }
      if (!Number.isFinite(t)) break;                                 // off into the sky
      path += t; o = [o[0] + d[0] * t, o[1] + d[1] * t, o[2] + d[2] * t]; e *= 1 - soak;
      const out = -Math.sign(d[axis]) || 1;                           // the side of the surface it came from
      if (rand() < scatter) { wild = true; const q = 2 * rand() - 1, g = 2 * Math.PI * rand(), r = Math.sqrt(1 - q * q); d = [r * Math.cos(g), q, r * Math.sin(g)]; if (d[axis] * out < 0) d[axis] = -d[axis]; }
      else d[axis] = -d[axis];
      o = [o[0] + d[0] * 1e-4, o[1] + d[1] * 1e-4, o[2] + d[2] * 1e-4];
    }
  }
  // rays of one echo may land a sample apart: they are one arrival, and their energy adds before the root is taken
  for (let i = 1; i < n - 1; i++) if (energy[i] > 0 && energy[i] >= energy[i - 1] && energy[i] >= energy[i + 1]) for (const j of [i - 1, i + 1]) if (energy[j] > 0) { energy[i] += energy[j]; side[i] += side[j]; loose[i] |= loose[j]; energy[j] = 0; side[j] = 0; }
  const L = new Float32Array(n), R = new Float32Array(n);
  let all = 0;
  for (let i = 0; i < n; i++) if (energy[i] > 0) { const amp = Math.sqrt(energy[i]) * (loose[i] && rand() < .5 ? -1 : 1), s = clamp(side[i] / energy[i], -1, 1); L[i] = amp * Math.sqrt(.5 * (1 - .8 * s)) * Math.SQRT2; R[i] = amp * Math.sqrt(.5 * (1 + .8 * s)) * Math.SQRT2; all += energy[i]; }
  // the country round the scene: a wash of small echoes, each ear its own
  if (around) {
    const whole = 10 ** (around.back / 10), env = new Float64Array(n); let sum = 0;
    for (let i = 0; i < n; i++) { const t = i / sr; env[i] = Math.min(1, Math.max(0, (t - .08) / .2)) ** 2 * Math.exp(-13.8 * t / around.rings); sum += env[i]; }
    for (let i = 0; i < n; i++) { const a = Math.sqrt(whole * env[i] / sum) * 1.73; L[i] += a * (2 * rand() - 1); R[i] += a * (2 * rand() - 1); }
    all += whole;
  }
  // how long it rings: the time by which nine tenths of the echoes' energy, and then 99.9 %, has come
  let run = 0, t30 = seconds; for (let i = 0; i < n; i++) { run += energy[i]; if (run >= .999 * all) { t30 = i / sr; break; } }
  return { L, R, sr, arrivals, seconds, total: all, decay: +(2 * t30).toFixed(2), bounced: arrivals ? +(bounced / arrivals).toFixed(1) : 0 };
}

// ── places to try ─────────────────────────────────────────────────────
// The charge is at the origin, half a metre up; the listener is taken to stand south of it (−z).
const pane = (name, x, y, z, w, h, facing = "z") => ({ name, material: "glass", shape: "plate", at: [x, y, z], size: facing === "z" ? [w, h, .004] : [.004, h, w], thick: .004, fixed: true });
export const SCENES = {
  // a glasshouse five metres off on a paved floor, a brick wall behind it, pots on the ground
  greenhouse: (rand, o = {}) => ({ ground: "concrete", around: "woods",
    boxes: [{ xMin: -7, xMax: 7, yMin: 0, yMax: 2.2, zMin: 9, zMax: 9.3, material: "brick" }],
    things: [
      ...Array.from({ length: 5 }, (_, i) => pane("pane", -4 + 2 * i, 1.5, 5, 1.9, 1.4)), ...Array.from({ length: 5 }, (_, i) => pane("pane", -4 + 2 * i, 1.5, 8, 1.9, 1.4)),
      ...Array.from({ length: 3 }, (_, i) => pane("end pane", -5, 1.5, 5.6 + .95 * i, .9, 1.4, "x")), ...Array.from({ length: 3 }, (_, i) => pane("end pane", 5, 1.5, 5.6 + .95 * i, .9, 1.4, "x")),
      ...Array.from({ length: 10 }, (_, i) => ({ name: "roof pane", material: "glass", shape: "plate", at: [-4.5 + i, 2.3, 6.5], size: [.95, .004, 2.9], thick: .004, fixed: true })),
      ...Array.from({ length: 14 }, () => ({ name: "clay pot", round: true, material: "ceramic", shape: "shell", at: [-4 + 8 * rand(), .12, 5.4 + 2.2 * rand()], size: [.22, .22, .22], thick: .008 })),
      { name: "propane bottle", material: "steel", shape: "shell", at: [4.2, .3, 6], size: [.3, .6, .3], thick: .003, gas: { bar: 8, litres: 25 } },
      ...Array.from({ length: 4 }, () => ({ name: "spray can", material: "steel", shape: "shell", at: [-4 + 8 * rand(), .1, 5.4 + 2 * rand()], size: [.065, .2, .065], thick: .0003, gas: { bar: 6, litres: .4 } })),
      ...Array.from({ length: 6 }, () => ({ name: "seed tray", material: "wood", shape: "plate", at: [-4 + 8 * rand(), .9, 5.5 + 2 * rand()], size: [.6, .012, .4], thick: .012 })),
    ] }),
  // sheet steel, drums, a car, bottles, bricks, on concrete, walled in
  scrapyard: (rand, o = {}) => ({ ground: "concrete", around: "town",
    boxes: [{ xMin: -14, xMax: 14, yMin: 0, yMax: 4, zMin: 12, zMax: 12.4, material: "concrete" }, { xMin: 13, xMax: 13.4, yMin: 0, yMax: 4, zMin: -8, zMax: 12, material: "concrete" }, { xMin: -13.4, xMax: -13, yMin: 0, yMax: 4, zMin: -8, zMax: 12, material: "concrete" }],
    things: [
      ...Array.from({ length: 6 }, (_, i) => ({ name: "steel sheet", material: "steel", shape: "plate", at: [-7.5 + 3 * i, 1.1, 7], size: [2.4, 2, .001], thick: .001, fixed: i % 2 === 0 })),
      ...Array.from({ length: 7 }, () => ({ name: "oil drum", material: "steel", shape: "shell", at: [-8 + 16 * rand(), .45, 3 + 3 * rand()], size: [.58, .88, .58], thick: .0009 })),
      { name: "car", material: "steel", shape: "shell", at: [6, .7, 4.5], size: [1.8, 1.4, 4.2], thick: .0008, fixed: true },
      ...[[5.1, 1.1, 3.6], [5.1, 1.1, 5.2], [6.9, 1.1, 3.6], [6.9, 1.1, 5.2]].map(([x, y, z]) => pane("car window", x, y, z, .9, .5, "x")), pane("windscreen", 6, 1.15, 2.4, 1.5, .7),
      ...Array.from({ length: 24 }, () => ({ name: "bottle", material: "glass", shape: "shell", at: [-6 + 12 * rand(), .14 + (rand() < .4 ? .9 : 0), 2.5 + 4 * rand()], size: [.075, .26, .075], thick: .003 })),
      ...Array.from({ length: 30 }, () => ({ name: "brick", material: "brick", shape: "block", at: [-3 + 6 * rand(), .05 + .1 * Math.floor(3 * rand()), 2 + 1.5 * rand()], size: [.215, .065, .1] })),
      ...Array.from({ length: 5 }, () => ({ name: "tyre", round: true, material: "rubber", shape: "shell", at: [-8 + 16 * rand(), .32, 2.5 + 4 * rand()], size: [.62, .22, .62], thick: .012, gas: { bar: 2.2, litres: 30 } })),
      ...Array.from({ length: 8 }, () => ({ name: "spray can", material: "steel", shape: "shell", at: [-7 + 14 * rand(), .1, 2.5 + 4 * rand()], size: [.065, .2, .065], thick: .0003, gas: { bar: 6, litres: .4 } })),
      ...[-10, 10].map((x) => ({ name: "gas cylinder", material: "steel", shape: "shell", at: [x, .7, 8], size: [.23, 1.4, .23], thick: .004, fixed: true, rooted: true, gas: { bar: 14, litres: 40 } })),
      ...Array.from({ length: 5 }, () => ({ name: "hubcap", round: true, material: "steel", shape: "plate", at: [-7 + 14 * rand(), .3, 3 + 3 * rand()], size: [.38, .38, .0012], thick: .0012 })),
    ] }),
  // a wooden fence, crates, planks and a low brick wall on grass
  yard: (rand, o = {}) => ({ ground: "grass", around: "town",
    boxes: [{ xMin: -9, xMax: 9, yMin: 0, yMax: 6, zMin: 14, zMax: 15, material: "brick" }],
    things: [
      ...Array.from({ length: 8 }, (_, i) => ({ name: "fence panel", material: "wood", shape: "plate", at: [-6.3 + 1.8 * i, .9, 4], size: [1.75, 1.8, .012], thick: .012, fixed: true })),
      ...Array.from({ length: 9 }, () => ({ name: "crate", material: "wood", shape: "shell", at: [-5 + 10 * rand(), .25, 5 + 4 * rand()], size: [.5, .5, .5], thick: .009 })),
      ...Array.from({ length: 10 }, () => ({ name: "plank", material: "wood", shape: "plate", at: [-5 + 10 * rand(), .5 + rand(), 5 + 3 * rand()], size: [2 + rand(), .022, .12], thick: .022 })),
      ...Array.from({ length: 3 }, (_, i) => ({ name: "garden wall", material: "brick", shape: "plate", at: [-4 + 4 * i, .5, 9], size: [3.9, 1, .1], thick: .1, fixed: true })),
      ...Array.from({ length: 6 }, (_, i) => pane("shed window", -3 + 1.2 * i, 1.6, 12, 1.1, .9)),
      ...[-4, 3].map((x) => ({ name: "propane bottle", material: "steel", shape: "shell", at: [x, .3, 6.5], size: [.3, .6, .3], thick: .003, gas: { bar: 8, litres: 25 } })),
      ...Array.from({ length: 5 }, () => ({ name: "spray can", material: "steel", shape: "shell", at: [-5 + 10 * rand(), .1, 5 + 4 * rand()], size: [.065, .2, .065], thick: .0003, gas: { bar: 6, litres: .4 } })),
      ...Array.from({ length: 10 }, () => ({ name: "flower pot", material: "ceramic", shape: "shell", at: [-5 + 10 * rand(), .1, 5 + 5 * rand()], size: [.2, .2, .2], thick: .007 })),
    ] }),
  // an armoury yard: ammunition boxes with their fuses lit, going off on a beat (`beat` seconds a step, over
  // `seconds`; one step in four is a big one), among steel sheets, drums, helmets, shell cases and bottles
  armoury: (rand, o = {}) => {
    const beat = o.beat ?? .25, steps = Math.round((o.seconds ?? 6) / beat), fuses = [];
    for (let k = 1; k <= steps; k++) if (k % 4 === 0 || rand() < (o.busy ?? .5)) fuses.push([(o.start ?? .35) + k * beat + .008 * (rand() - .5), k % 4 === 0 ? .35 + .3 * rand() : .04 + .1 * rand()]);
    return { ground: "concrete", around: "town",
      boxes: [{ xMin: -9, xMax: 9, yMin: 0, yMax: 3.5, zMin: 11, zMax: 11.4, material: "concrete" }, { xMin: 9, xMax: 9.4, yMin: 0, yMax: 3.5, zMin: -4, zMax: 11, material: "concrete" }, { xMin: -9.4, xMax: -9, yMin: 0, yMax: 3.5, zMin: -4, zMax: 11, material: "concrete" }],
      things: [
        ...fuses.map(([at, kg]) => ({ name: kg > .3 ? "shell crate" : "ammunition box", material: "steel", shape: "shell", at: [-6 + 12 * rand(), .1 + (rand() < .3 ? .5 : 0), 2 + 7 * rand()], size: [.3, .18, .15], thick: .001, explodes: { kg, at, feels: 9e9 } })),
        ...Array.from({ length: 7 }, (_, i) => ({ name: "steel sheet", material: "steel", shape: "plate", at: [-7.5 + 2.5 * i, 1.1, 10.2], size: [2.3, 2, .001], thick: .001, fixed: true })),
        ...Array.from({ length: 5 }, () => ({ name: "oil drum", material: "steel", shape: "shell", at: [-7 + 14 * rand(), .45, 3 + 6 * rand()], size: [.58, .88, .58], thick: .0009 })),
        ...Array.from({ length: 10 }, () => ({ name: "helmet", round: true, material: "steel", shape: "shell", at: [-6 + 12 * rand(), .1, 2 + 7 * rand()], size: [.26, .16, .26], thick: .001 })),
        ...Array.from({ length: 40 }, () => ({ name: "shell case", material: "steel", shape: "plate", at: [-6 + 12 * rand(), .03, 2 + 7 * rand()], size: [.16, .04, .04], thick: .001 })),
        ...Array.from({ length: 14 }, () => ({ name: "bottle", material: "glass", shape: "shell", at: [-6 + 12 * rand(), .14 + (rand() < .5 ? .8 : 0), 2 + 7 * rand()], size: [.075, .26, .075], thick: .003 })),
        ...Array.from({ length: 14 }, () => ({ name: "brick", material: "brick", shape: "block", at: [-6 + 12 * rand(), .05, 2 + 7 * rand()], size: [.215, .065, .1] })),
        ...Array.from({ length: 4 }, () => ({ name: "mess tin lid", round: true, material: "steel", shape: "plate", at: [-5 + 10 * rand(), .02, 2 + 6 * rand()], size: [.18, .0006, .18], thick: .0006 })),
      ] };
  },
  // a fireworks stall: sixty shells that go when the blast or a blow reaches them, each setting off its neighbours
  fireworks: (rand) => ({ ground: "asphalt", around: "city",
    boxes: [{ xMin: -8, xMax: 8, yMin: 0, yMax: 9, zMin: 9, zMax: 16, material: "concrete" }],
    things: [
      ...Array.from({ length: 60 }, () => ({ name: "firework shell", material: "wood", shape: "shell", at: [-3.5 + 7 * rand(), .3 + 1.2 * rand(), 3.5 + 3 * rand()], size: [.1, .1, .1], thick: .004, explodes: { kg: .02 + .09 * rand() ** 2, feels: 14e3, fuse: .03 + .7 * rand() ** 2 } })),
      ...Array.from({ length: 8 }, () => ({ name: "crate", material: "wood", shape: "shell", at: [-3.5 + 7 * rand(), .25, 3.5 + 3 * rand()], size: [.5, .5, .5], thick: .009 })),
      ...Array.from({ length: 4 }, (_, i) => ({ name: "steel shutter", material: "steel", shape: "plate", at: [-3.6 + 2.4 * i, 1.3, 7.2], size: [2.3, 2.4, .0008], thick: .0008, fixed: true })),
      ...Array.from({ length: 5 }, (_, i) => pane("shop window", -6 + 3 * i, 1.6, 8.99, 2.2, 1.8)),
      ...Array.from({ length: 10 }, () => ({ name: "bottle", material: "glass", shape: "shell", at: [-4 + 8 * rand(), .14, 3 + 4 * rand()], size: [.075, .26, .075], thick: .003 })),
      ...Array.from({ length: 6 }, () => ({ name: "tin lid", round: true, material: "steel", shape: "plate", at: [-4 + 8 * rand(), .02, 3 + 4 * rand()], size: [.2, .0005, .2], thick: .0005 })),
    ] }),
  // scaffolding up the face of a building, six storeys: poles, boards, sheets and panes, a skip at the foot
  scaffold: (rand, o = {}) => ({ ground: "concrete", around: "city",
    boxes: [{ xMin: -12, xMax: 12, yMin: 0, yMax: 22, zMin: 7, zMax: 17, material: "concrete" }],
    things: [
      ...Array.from({ length: 6 }, (_, f) => f).flatMap((f) => [
        ...Array.from({ length: 6 }, (_, i) => pane("window", -8.75 + 3.5 * i, 2.2 + 3.3 * f, 6.99, 1.6, 1.8)),
        ...Array.from({ length: 5 }, (_, i) => ({ name: "scaffold board", material: "wood", shape: "plate", at: [-8 + 4 * i, 1.1 + 3.3 * f, 5.6], size: [3.9, .038, .225], thick: .038, fixed: true })),
        ...Array.from({ length: 5 }, (_, i) => ({ name: "scaffold pole", material: "steel", shape: "plate", at: [-8 + 4 * i, 2 + 3.3 * f, 5], size: [3.8, .048, .048], thick: .004, fixed: true })),
        ...Array.from({ length: 2 }, () => ({ name: "roofing sheet", material: "steel", shape: "plate", at: [-9 + 18 * rand(), 1.25 + 3.3 * f, 5.6], size: [2, .001, .9], thick: .0007, fixed: true })),
        ...Array.from({ length: 3 }, () => ({ name: "bucket", round: true, material: "steel", shape: "shell", at: [-9 + 18 * rand(), 1.3 + 3.3 * f, 5.6], size: [.3, .3, .3], thick: .0006 })),
        ...Array.from({ length: 4 }, () => ({ name: "brick", material: "brick", shape: "block", at: [-9 + 18 * rand(), 1.2 + 3.3 * f, 5.6], size: [.215, .065, .1] })),
      ]),
      ...[-7, 2, 8].map((x) => ({ name: "gas cylinder", material: "steel", shape: "shell", at: [x, .7, 4.2], size: [.23, 1.4, .23], thick: .004, gas: { bar: 14, litres: 40 } })),
      ...Array.from({ length: 8 }, () => ({ name: "spray can", material: "steel", shape: "shell", at: [-8 + 16 * rand(), .1, 5.6], size: [.065, .2, .065], thick: .0003, gas: { bar: 6, litres: .4 } })),
      { name: "skip", material: "steel", shape: "shell", at: [0, .7, 3.2], size: [3.4, 1.4, 1.7], thick: .003, fixed: true, rooted: true },
      ...Array.from({ length: 6 }, () => ({ name: "paint tin lid", round: true, material: "steel", shape: "plate", at: [-6 + 12 * rand(), .05, 2 + 3 * rand()], size: [.17, .0004, .17], thick: .0004 })),
    ] }),
  // a street: two rows of buildings with windows, a car, bins, on asphalt
  street: (rand, o = {}) => ({ ground: "asphalt", around: "city",
    boxes: [{ xMin: 7, xMax: 17, yMin: 0, yMax: 13, zMin: -45, zMax: 45, material: "concrete" }, { xMin: -17, xMax: -7, yMin: 0, yMax: 13, zMin: -45, zMax: 45, material: "concrete" }],
    things: [
      ...[-6.99, 6.99].flatMap((x) => [2, 5.2, 8.4].flatMap((y) => Array.from({ length: 9 }, (_, i) => pane(y < 3 ? "shop window" : "window", x, y, -12 + 3 * i, y < 3 ? 2.4 : 1.2, y < 3 ? 2 : 1.5, "x")))),
      { name: "car", material: "steel", shape: "shell", at: [4.6, .7, 6], size: [1.8, 1.4, 4.2], thick: .0008, fixed: true },
      ...[[3.69, 1.1, 5.2], [3.69, 1.1, 6.8], [5.51, 1.1, 5.2], [5.51, 1.1, 6.8]].map(([x, y, z]) => pane("car window", x, y, z, .9, .5, "x")),
      ...Array.from({ length: 4 }, (_, i) => ({ name: "steel bin", round: true, material: "steel", shape: "shell", at: [-5.6, .5, -6 + 4 * i], size: [.5, 1, .5], thick: .001 })),
      ...Array.from({ length: 12 }, () => ({ name: "bottle", material: "glass", shape: "shell", at: [-5.5 + 11 * rand(), .14, -5 + 12 * rand()], size: [.075, .26, .075], thick: .003 })),
      ...[[3.6, 4.6], [3.6, 7.4], [5.6, 4.6], [5.6, 7.4]].map(([x, z]) => ({ name: "tyre", material: "rubber", shape: "shell", at: [x, .32, z], size: [.22, .62, .62], thick: .012, fixed: true, rooted: true, gas: { bar: 2.3, litres: 30 } })),
      ...Array.from({ length: 6 }, () => ({ name: "spray can", material: "steel", shape: "shell", at: [-5.5 + 11 * rand(), .1, -5 + 12 * rand()], size: [.065, .2, .065], thick: .0003, gas: { bar: 6, litres: .4 } })),
      ...Array.from({ length: 3 }, (_, i) => ({ name: "road sign", material: "steel", shape: "plate", at: [5.8, 2.4, -8 + 7 * i], size: [.6, .6, .002], thick: .002, fixed: true })),
    ] }),
};
