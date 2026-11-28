// explosion.mjs — an explosion, simulated and then heard. No samples, and no shaped noise standing in for
// any of it.
//
//   1 · the burst    A sphere of gas holding the charge's energy lets go in still air. The Euler equations
//                    in spherical symmetry (finite volumes, MUSCL slopes, HLLC fluxes, Heun steps) carry it
//                    out past pressure probes. The shock, the suction behind it and the second shock (the
//                    rarefaction falling in on the centre and bouncing) come out of the solve, not a formula.
//                    It is solved once, for 1 kg of TNT: every other yield is the same wave with its lengths
//                    and times multiplied by the cube root of the mass (Hopkinson–Cranz).
//   2 · the air      Past the last probe the wave is a weak shock: it spreads as 1/r, and it lengthens and
//                    loses a little more because its crest outruns its foot (Landau). The air takes the top
//                    off in proportion to distance and to frequency squared.
//   3 · the scene    What the blast does to the things round it is rax/smash.mjs, the world's own code: a
//                    scene of panes, fences, drums, bricks and walls. The solve's pressure and push at
//                    each thing decide what breaks and how fast its pieces leave; they fly, land, bounce
//                    and break what they hit; every collision rings the two things that met at their own
//                    modes. And the place answers: rays cast off the scene's boxes are the echoes, and
//                    both the blast and the wreckage are heard through them.
//   4 · the fire     The fuel the charge flings out and lights (rax/smash.mjs `burn`): thousands of pockets
//                    of vapour, each lighting when the flame reaches it and swelling to seven times its
//                    size. The swelling is the sound: big pockets whoomph, small ones crack, and what is
//                    left on the ground goes on popping. Heard through the place, like everything else.
//
// Everything is pascals until the end, and nothing is set against anything else by hand.
//
//   import { explosion } from "../../lib/explosion.mjs";
//   const { L, R, onset, report } = explosion({ kg: 5, metres: 30, scene: "yard" });
import { smash, hear, echoes, burn, SCENES } from "../../rax/smash.mjs";
export { SCENES };

export const P0 = 101_325, RHO0 = 1.204, GAMMA = 1.4, C0 = Math.sqrt(GAMMA * P0 / RHO0);   // still air at 20 °C: 343 m/s
const TNT = 4.184e6;                        // joules in a kilogram
const PROBES = [1.5, 3, 6, 12];             // where the solve is listened to, metres from 1 kg (so, scaled distance)
const rng = (seed) => () => ((seed = (seed * 1664525 + 1013904223) >>> 0) / 2 ** 32);
const dB = (x) => +(20 * Math.log10(Math.max(x, 1e-12))).toFixed(1);

// ── 1 · the burst ─────────────────────────────────────────────────────
// Kinney & Graham (1985), fits to measured free-air bursts of TNT, to check the solve against:
// peak overpressure (Pa) and the length of the positive phase (s, for 1 kg) at scaled distance z.
export const kinneyGraham = (z) => ({
  peak: P0 * 808 * (1 + (z / 4.5) ** 2) / Math.sqrt((1 + (z / .048) ** 2) * (1 + (z / .32) ** 2) * (1 + (z / 1.35) ** 2)),
  positive: .98 * (1 + (z / .54) ** 10) / ((1 + (z / .02) ** 3) * (1 + (z / .74) ** 6) * Math.sqrt(1 + (z / 6.9) ** 2)),
});

const bursts = new Map();
// dx: cell size (m). radius: the sphere the energy starts in (the charge itself is 5.3 cm across the radius;
// starting in a wider, thinner sphere of the same energy keeps an ideal gas honest and leaves the far field
// alone). reach: how far the grid goes, far enough that nothing comes back off its end while a probe listens.
export function burst({ dx = .01, cfl = .4, radius = .1, reach = 21, seconds = .085, rate = 400_000 } = {}) {
  const key = [dx, cfl, radius, reach, seconds, rate].join();
  if (bursts.has(key)) return bursts.get(key);
  const n = Math.ceil(reach / dx), G1 = GAMMA - 1, E0 = P0 / G1;
  const rho = new Float64Array(n), mom = new Float64Array(n), en = new Float64Array(n);
  const r1 = new Float64Array(n), m1 = new Float64Array(n), e1 = new Float64Array(n);
  const dr = new Float64Array(n), dm = new Float64Array(n), de = new Float64Array(n);
  const wr = new Float64Array(n), wu = new Float64Array(n), wp = new Float64Array(n);
  const sr = new Float64Array(n), su = new Float64Array(n), sp = new Float64Array(n);
  const fr = new Float64Array(n + 1), fm = new Float64Array(n + 1), fe = new Float64Array(n + 1);
  const area = new Float64Array(n + 1), vol = new Float64Array(n);
  for (let i = 0; i <= n; i++) area[i] = (i * dx) ** 2;
  const ball = 4 / 3 * Math.PI * radius ** 3;
  for (let i = 0; i < n; i++) {
    const a = i * dx, b = a + dx;
    vol[i] = (b ** 3 - a ** 3) / 3;
    const inside = Math.max(0, Math.min(b, radius) ** 3 - a ** 3) / (b ** 3 - a ** 3);
    rho[i] = RHO0 + inside / ball; en[i] = E0 + inside * TNT / ball;
  }
  const limited = (a, b) => (a * b > 0 ? 2 * a * b / (a + b) : 0);             // van Leer
  let top = 0;                                                                   // fastest signal seen in the last pass
  // the rate of change of every cell out to `act`: what crosses its two faces, and the push of pressure on
  // a shell that is wider outside than in
  function rates(q, m, e, act) {
    for (let i = 0; i < act; i++) { const d = q[i], u = m[i] / d; wr[i] = d; wu[i] = u; wp[i] = Math.max(1e-3, G1 * (e[i] - .5 * d * u * u)); }
    for (let i = 0; i < act; i++) {
      if (i === act - 1) { sr[i] = su[i] = sp[i] = 0; continue; }
      const j = i ? i - 1 : 0, flip = i ? 1 : -1;                               // at the centre the neighbour is the cell's own mirror
      sr[i] = limited(wr[i] - wr[j], wr[i + 1] - wr[i]); su[i] = limited(wu[i] - flip * wu[j], wu[i + 1] - wu[i]); sp[i] = limited(wp[i] - wp[j], wp[i + 1] - wp[i]);
      if (wr[i] - .5 * Math.abs(sr[i]) <= 0 || wp[i] - .5 * Math.abs(sp[i]) <= 0) sr[i] = su[i] = sp[i] = 0;
    }
    top = 0;
    fr[0] = fm[0] = fe[0] = 0;                                                  // no area at the centre
    for (let f = 1; f <= act; f++) {
      const a = f - 1, b = Math.min(f, act - 1), edge = f === act;
      const dL = wr[a] + .5 * sr[a], uL = wu[a] + .5 * su[a], pL = wp[a] + .5 * sp[a];
      const dR = edge ? dL : wr[b] - .5 * sr[b], uR = edge ? uL : wu[b] - .5 * su[b], pR = edge ? pL : wp[b] - .5 * sp[b];
      const cL = Math.sqrt(GAMMA * pL / dL), cR = Math.sqrt(GAMMA * pR / dR);
      const SL = Math.min(uL - cL, uR - cR), SR = Math.max(uL + cL, uR + cR);
      top = Math.max(top, -SL, SR);
      const EL = pL / G1 + .5 * dL * uL * uL, ER = pR / G1 + .5 * dR * uR * uR;
      if (SL >= 0) { fr[f] = dL * uL; fm[f] = dL * uL * uL + pL; fe[f] = uL * (EL + pL); continue; }
      if (SR <= 0) { fr[f] = dR * uR; fm[f] = dR * uR * uR + pR; fe[f] = uR * (ER + pR); continue; }
      const S = (pR - pL + dL * uL * (SL - uL) - dR * uR * (SR - uR)) / (dL * (SL - uL) - dR * (SR - uR));
      if (S >= 0) {
        const k = dL * (SL - uL) / (SL - S), eS = k * (EL / dL + (S - uL) * (S + pL / (dL * (SL - uL))));
        fr[f] = dL * uL + SL * (k - dL); fm[f] = dL * uL * uL + pL + SL * (k * S - dL * uL); fe[f] = uL * (EL + pL) + SL * (eS - EL);
      } else {
        const k = dR * (SR - uR) / (SR - S), eS = k * (ER / dR + (S - uR) * (S + pR / (dR * (SR - uR))));
        fr[f] = dR * uR + SR * (k - dR); fm[f] = dR * uR * uR + pR + SR * (k * S - dR * uR); fe[f] = uR * (ER + pR) + SR * (eS - ER);
      }
    }
    for (let i = 0; i < act; i++) {
      const a = area[i], b = area[i + 1], v = vol[i];
      dr[i] = -(b * fr[i + 1] - a * fr[i]) / v; dm[i] = -(b * fm[i + 1] - a * fm[i]) / v + wp[i] * (b - a) / v; de[i] = -(b * fe[i + 1] - a * fe[i]) / v;
    }
  }
  const at = PROBES.map((z) => Math.min(n - 1, Math.round(z / dx - .5))), count = Math.ceil(seconds * rate);
  const records = PROBES.map(() => new Float32Array(count)), was = PROBES.map(() => 0);
  const over = (i) => G1 * (en[i] - .5 * mom[i] * mom[i] / rho[i]) - P0;
  let t = 0, next = 0, front = Math.ceil(radius / dx) + 2, steps = 0;
  rates(rho, mom, en, Math.min(n, front + 6));
  while (next < count) {
    const act = Math.min(n, front + 6), dt = cfl * dx / top;
    for (let i = 0; i < act; i++) { r1[i] = rho[i] + dt * dr[i]; m1[i] = mom[i] + dt * dm[i]; e1[i] = en[i] + dt * de[i]; if (r1[i] < 1e-6) r1[i] = 1e-6; }
    rates(r1, m1, e1, act);
    for (let i = 0; i < act; i++) {
      rho[i] = Math.max(1e-6, .5 * (rho[i] + r1[i] + dt * dr[i])); mom[i] = .5 * (mom[i] + m1[i] + dt * dm[i]); en[i] = .5 * (en[i] + e1[i] + dt * de[i]);
      const floor = .5 * mom[i] * mom[i] / rho[i] + 1e-3 / G1; if (en[i] < floor) en[i] = floor;
    }
    for (let k = front; k < Math.min(n, front + 5); k++) if (Math.abs(en[k] - E0) > 1e-4 * E0) front = k + 1;
    const now = at.map(over);
    while (next < count && next / rate <= t + dt) { const u = (next / rate - t) / dt; for (let k = 0; k < PROBES.length; k++) records[k][next] = was[k] + (now[k] - was[k]) * u; next++; }
    for (let k = 0; k < PROBES.length; k++) was[k] = now[k];
    t += dt; steps++;
    rates(rho, mom, en, Math.min(n, front + 6));
  }
  // what each probe heard, measured, and the running integral that later lets any sample rate read it
  const probes = PROBES.map((z, k) => {
    const x = records[k], cum = new Float64Array(count + 1);
    let peak = 0, pi = 0;
    for (let i = 0; i < count; i++) if (x[i] > peak) { peak = x[i]; pi = i; }
    // A shock is a jump, thinner than any cell: the grid spread this one over three or four. The climb to the
    // peak is taken out, so the wave begins at its crest and has its crack back.
    x.fill(0, 0, pi);
    for (let i = 0; i < count; i++) cum[i + 1] = cum[i] + x[i] / rate;
    const a = pi;
    let zero = pi; while (zero < count - 1 && x[zero] > 0) zero++;
    let low = 0, li = zero; for (let i = zero; i < count; i++) if (x[i] < low) { low = x[i]; li = i; }
    // the second shock: the steepest rise after the first one has gone by, taken over a tenth of a millisecond
    const w = Math.round(rate * 1e-4); let jump = 0, ji = 0;
    for (let i = zero; i < count - w; i++) if (x[i + w] - x[i] > jump) { jump = x[i + w] - x[i]; ji = i; }
    const kg = kinneyGraham(z);
    return { z, x, cum, arrival: a / rate, peak, positive: (zero - a) / rate, impulse: cum[zero] - cum[a], suction: low, suctionAt: (li - a) / rate,
      second: { rise: jump, after: (ji - a) / rate }, reference: kg, peakError: peak / kg.peak - 1, positiveError: (zero - a) / rate / kg.positive - 1 };
  });
  const out = { dx, radius, rate, seconds, cells: n, steps, probes };
  bursts.set(key, out);
  return out;
}

// The solve against Kinney & Graham, as rows.
export const check = (options) => burst(options).probes.map((p) => ({
  "Z m/kg^⅓": p.z, "peak kPa": +(p.peak / 1e3).toFixed(1), "K&G kPa": +(p.reference.peak / 1e3).toFixed(1), "peak off": `${Math.round(p.peakError * 100)} %`,
  "positive ms": +(p.positive * 1e3).toFixed(2), "K&G ms": +(p.reference.positive * 1e3).toFixed(2), "length off": `${Math.round(p.positiveError * 100)} %`,
  "arrives ms": +(p.arrival * 1e3).toFixed(2), "suction kPa": +(p.suction / 1e3).toFixed(2), "2nd shock kPa": +(p.second.rise / 1e3).toFixed(2), "2nd after ms": +(p.second.after * 1e3).toFixed(2),
}));

// ── 2 · the air ───────────────────────────────────────────────────────
// The blast as it passes a point `metres` from `kg` of TNT: pascals at `sr`, starting `lead` seconds before
// the shock. It reads the nearest probe inside that distance and carries the wave the rest of the way as a
// weak shock, which lengthens by s = √(1 + σ·ln(r/r0)) and falls as (r0/r)/s.
// σ is Landau's for a triangle, (γ+1)/(2γ)·(p/P0)·r0/(c·T), times STEEP: this wave falls away behind its
// front faster than a triangle does, so its crest is eaten sooner and it lengthens less. 0.35 is fitted: it
// holds peak and length within 5 % of Kinney & Graham from 12 to 60 m/kg^⅓.
const STEEP = .35;
function shockAt(kg, metres, solve) {
  const sim = burst(solve), scale = Math.cbrt(kg), z = metres / scale, p = sim.probes.findLast((q) => q.z <= z) ?? sim.probes[0];
  const sigma = STEEP * (GAMMA + 1) / (2 * GAMMA) * (p.peak / P0) * p.z / (C0 * p.positive);
  const s = z > p.z ? Math.sqrt(1 + sigma * Math.log(z / p.z)) : 1, gain = p.z / z / s, stretch = scale * s;
  return { sim, p, z, s, gain, stretch, arrival: p.arrival * scale + Math.max(0, metres - p.z * scale) / C0, peak: p.peak * gain, positive: p.positive * stretch, impulse: p.impulse * gain * stretch };
}
// The same as a law for rax/smash.mjs: what a thing `metres` from `kg` of TNT is hit with.
export const blastLaw = (solve) => (kg, metres) => { const { peak, positive, impulse, arrival } = shockAt(kg, metres, solve); return { peak, positive, impulse, arrival }; };
export function blastAt(kg, metres, sr = 48_000, { lead = .002, solve } = {}) {
  const { sim, p, z, s, gain, stretch, arrival, peak, positive } = shockAt(kg, metres, solve);
  const n = Math.ceil((lead + (sim.seconds - p.arrival) * stretch) * sr), x = new Float32Array(n), w = 1 / sr / stretch, last = p.cum.length - 1;
  const I = (t) => { const k = Math.max(0, Math.min(last - 1e-9, t * sim.rate)), j = Math.floor(k); return p.cum[j] + (p.cum[j + 1] - p.cum[j]) * (k - j); };
  for (let i = 0; i < n; i++) { const t = p.arrival + (i / sr - lead) / stretch; x[i] = gain * (I(t + w / 2) - I(t - w / 2)) / w; }
  // let the end go quietly: the record stops while the air is still settling
  const fade = Math.min(n, Math.round(.004 * stretch * sr)); for (let i = 0; i < fade; i++) x[n - 1 - i] *= i / fade;
  return { x, lead, arrival, z, probe: p.z, stretch: s, peak, positive, inside: z < p.z };
}

// What the air takes: about 1.6e-9·f² dB a metre (20 °C, half humid; right near 4–8 kHz, kind below), which
// is a Gaussian in frequency and so a Gaussian in time.
export function absorb(x, metres, sr) {
  const sigma = Math.sqrt(1.84e-10 * metres / (2 * Math.PI ** 2)) * sr;
  if (sigma < .25) return x;
  const r = Math.ceil(3.5 * sigma), k = new Float32Array(2 * r + 1); let sum = 0;
  for (let i = -r; i <= r; i++) sum += k[i + r] = Math.exp(-i * i / (2 * sigma * sigma));
  const y = new Float32Array(x.length);
  for (let i = 0; i < x.length; i++) { let a = 0; for (let j = Math.max(0, i - r), e = Math.min(x.length - 1, i + r); j <= e; j++) a += x[j] * k[j - i + r]; y[i] = a / sum; }
  return y;
}

// ── laying one sound through another ──────────────────────────────────
// x through h (what arrives, through the place's answer): a convolution, by Fourier's way.
function fft(re, im, inverse) {
  const n = re.length;
  for (let i = 1, j = 0; i < n; i++) { let bit = n >> 1; for (; j & bit; bit >>= 1) j ^= bit; j ^= bit; if (i < j) { const a = re[i]; re[i] = re[j]; re[j] = a; const b = im[i]; im[i] = im[j]; im[j] = b; } }
  for (let len = 2; len <= n; len <<= 1) {
    const ang = 2 * Math.PI / len * (inverse ? 1 : -1), wr = Math.cos(ang), wi = Math.sin(ang);
    for (let i = 0; i < n; i += len) for (let k = 0, cr = 1, ci = 0; k < len / 2; k++) {
      const a = i + k, b = a + len / 2, xr = re[b] * cr - im[b] * ci, xi = re[b] * ci + im[b] * cr;
      re[b] = re[a] - xr; im[b] = im[a] - xi; re[a] += xr; im[a] += xi;
      const t = cr * wr - ci * wi; ci = cr * wi + ci * wr; cr = t;
    }
  }
  if (inverse) for (let i = 0; i < n; i++) { re[i] /= n; im[i] /= n; }
}
function through(x, hs) {
  let n = 1; while (n < x.length + hs[0].length) n <<= 1;
  const xr = new Float64Array(n), xi = new Float64Array(n); xr.set(x); fft(xr, xi);
  return hs.map((h) => {
    const hr = new Float64Array(n), hi = new Float64Array(n); hr.set(h); fft(hr, hi);
    for (let i = 0; i < n; i++) { const a = xr[i] * hr[i] - xi[i] * hi[i]; hi[i] = xr[i] * hi[i] + xi[i] * hr[i]; hr[i] = a; }
    fft(hr, hi, true);
    return hr;
  });
}

// ── the whole of it ───────────────────────────────────────────────────
// kg: TNT, at the scene's origin half a metre up. metres: how far off the listener stands, to the south.
// azimuth: where the charge is heard, radians round the head (0 ahead, positive to the right). scene: one
// of SCENES by name, or a scene made for rax/smash.mjs. fuel: kg of petrol flung out and lit (by default
// what the charge's own products burn afterwards, 0.23 kg a kilogram); linger: seconds it burns on. mix: a gain on each layer:
//   blast     the shock as it arrives          place    the scene's echoes of it
//   smash     the breaking and the collisions  wreck    the scene's echoes of those
//   fire      the fireball
// mic: what records it, or null for the air itself. A microphone does not hear below `lowcut` Hz, and cannot
// take more than `max` dB SPL: past that its capsule and preamp flatten the wave. A shock of 4,000 Pa is
// 166 dB, so every recording of an explosion is of a clipped one: that flattening is the harsh, mid-heavy
// bang a recording has, and it is also why the breaking that follows can be heard at all, a thousandth of
// the shock's pressure and well inside what the microphone takes. overload: a gain ridden up after the bang
// (dB), for when there is no microphone. normalize: peak 1.
// sceneOptions: handed to the scene (the armoury's `beat`, `seconds`, `busy`). micMoves: "thrown" makes the
// microphone a thing in the scene, flung by the blast and heard from wherever it has got to; "sway" leaves it
// on a stand that every blast pushes and that swings back. Every blast in a chain is its own shock.
// The buffers start `lead` seconds before the shock; `onset` is the sample it lands on.
export function explosion({ kg = 5, metres = 30, azimuth = 0, scene = "yard", sceneOptions = {}, micMoves = null, fuel = null, linger = 3.5, seconds = null, seed = 1, sr = 48_000, mix = {},
  mic = { max: 128, lowcut: 65 }, highpass = 20, overload = 0, release = .12, flight = 9, normalize = true, lead = .005, rays = 150_000, solve } = {}) {
  const made = typeof scene === "string" ? SCENES[scene]?.(rng(seed * 31 + 5), sceneOptions) : scene, level = { blast: 1, place: 1, smash: 1, wreck: 1, fire: 1, ...mix };
  if (!made) throw new Error(`scene: one of ${Object.keys(SCENES).join(", ")}`);
  const charge = [0, .5, 0], listener = [-metres * Math.sin(azimuth), 1.6, -metres * Math.cos(azimuth)], facing = [0, 0, 1];
  const direct = Math.hypot(listener[0], listener[1] - charge[1], listener[2]);
  // the scene, broken and flown, and heard dry
  const law = blastLaw(solve), wrecked = smash(made, { kg, charge, blast: law, seed, seconds: Math.max(flight, (sceneOptions.seconds ?? 0) + 5), mic: micMoves === "thrown" ? listener : null }), last = wrecked.events.length ? wrecked.events.at(-1).t : 0;
  const wave = blastAt(kg, direct, sr, { solve }), heard = absorb(wave.x, direct, sr), begin = wave.arrival - lead;
  const place = echoes(made, { source: charge, listener, facing, rays, seed, sr });
  const burning = fuel ?? .23 * kg, fire = burning > 0 ? burn({ fuel: burning, charge, seed, linger }) : null;
  const total = Math.min(30, seconds ?? Math.max(1.5, Math.max(last, fire ? fire.lastS : 0, wrecked.blasts.at(-1).t) + direct / C0 - begin + 1.2 + .5 * place.decay)), n = Math.ceil(total * sr);
  // where the microphone is: thrown, it is where the scene put it; swaying, it is on a pole that each blast
  // shoves and that swings back at a little under once a second
  let path = wrecked.micPath;
  if (micMoves === "sway") {
    const dt = 1 / 240, count = Math.ceil((begin + total + 1) / dt), xyz = new Float32Array(count * 3), w = 2 * Math.PI * .85, kicks = wrecked.blasts.map((b) => { const o = listener.map((x, i) => x - b.at[i]), far = Math.hypot(...o); return { t: b.t + far / C0, v: o.map((x) => x / far * Math.min(5, .05 * law(b.kg, far).impulse)) }; });
    for (let i = 0, x = [0, 0, 0], v = [0, 0, 0]; i < count; i++) {
      for (const k of kicks) if (k.t >= i * dt && k.t < (i + 1) * dt) for (let a = 0; a < 3; a++) v[a] += k.v[a];
      for (let a = 0; a < 3; a++) { v[a] += (-w * w * x[a] - 2 * .09 * w * v[a]) * dt; x[a] += v[a] * dt; xyz[i * 3 + a] = listener[a] + x[a] * (a === 1 ? .3 : 1); }
    }
    path = { dt, xyz };
  }
  const here = (t) => { if (!path) return listener; const k = Math.max(0, Math.min(path.xyz.length / 3 - 1, Math.floor(t / path.dt))) * 3; return [path.xyz[k], path.xyz[k + 1], path.xyz[k + 2]]; };
  const dry = hear(wrecked, { listener, path, facing, sr, seconds: begin + total }), cut = Math.round(begin * sr);
  const layers = Object.fromEntries(["blast", "place", "smash", "wreck", "fire"].map((k) => [k, { L: new Float32Array(n), R: new Float32Array(n) }]));
  const s = Math.sin(azimuth), gl = Math.sqrt(1 - .6 * s), gr = Math.sqrt(1 + .6 * s);
  // every blast is its own shock, heard from where the microphone was when it went
  const blastMono = new Float32Array(n);
  for (const b of wrecked.blasts) {
    const lp = here(b.t), o = [b.at[0] - lp[0], b.at[1] - lp[1], b.at[2] - lp[2]], far = Math.max(.5, Math.hypot(...o)), w = b === wrecked.blasts[0] && !path ? { ...wave, x: heard } : blastAt(b.kg, far, sr, { solve });
    const x = w.x === heard ? heard : absorb(w.x, far, sr), i0 = Math.round((b.t + w.arrival - w.lead - begin) * sr), side = o[0] / far, l = Math.sqrt(1 - .6 * side), r = Math.sqrt(1 + .6 * side);
    for (let i = 0; i < x.length; i++) if (i0 + i >= 0 && i0 + i < n) { blastMono[i0 + i] += x[i]; layers.blast.L[i0 + i] += l * x[i]; layers.blast.R[i0 + i] += r * x[i]; }
  }
  const smashMono = new Float32Array(n);
  for (let i = 0; i < n; i++) { const l = dry.L[cut + i] ?? 0, r = dry.R[cut + i] ?? 0; layers.smash.L[i] = l; layers.smash.R[i] = r; smashMono[i] = .5 * (l + r); }
  // the place's answer loses its top with the length of each echo's path and with every surface on the way
  const answer = ["L", "R"].map((ch) => {
    const out = new Float32Array(place[ch].length), edges = [0, .04, .15, .45, 1.2, 99];
    for (let b = 0; b + 1 < edges.length; b++) {
      const a = Math.round(edges[b] * sr), z = Math.min(out.length, Math.round(edges[b + 1] * sr)); if (a >= z) continue;
      const part = new Float32Array(out.length); part.set(place[ch].subarray(a, z), a);
      const soft = absorb(part, C0 * .5 * (edges[b] + Math.min(edges[b + 1], 3)) + 30 * place.bounced, sr);
      for (let i = 0; i < out.length; i++) out[i] += soft[i];
    }
    return out;
  });
  // the fire: every pocket heard from where it lit, and all of it through the place too
  const fireMono = new Float32Array(n);
  if (fire) { const lit = hear({ ...wrecked, events: fire.events, whoosh: false }, { listener, path, facing, sr, seconds: begin + total }); for (let i = 0; i < n; i++) { const l = lit.L[cut + i] ?? 0, r = lit.R[cut + i] ?? 0; layers.fire.L[i] = l; layers.fire.R[i] = r; fireMono[i] = .5 * (l + r); } }
  for (const [from, to] of [[blastMono, "place"], [smashMono, "wreck"]]) through(from, answer).forEach((y, c) => { const o = layers[to][c ? "R" : "L"]; for (let i = 0; i < n; i++) o[i] = y[i]; });
  if (fire) through(fireMono, answer).forEach((y, c) => { const o = layers.fire[c ? "R" : "L"]; for (let i = 0; i < n; i++) o[i] += y[i]; });

  const peakOf = (x) => { let p = 0; for (let i = 0; i < x.length; i++) p = Math.max(p, Math.abs(x[i])); return p; };
  const pascals = Object.fromEntries(Object.entries(layers).map(([k, x]) => [k, Math.max(peakOf(x.L), peakOf(x.R))]));
  const L = new Float32Array(n), R = new Float32Array(n);
  for (const [k, x] of Object.entries(layers)) if (level[k]) for (let i = 0; i < n; i++) { L[i] += level[k] * x.L[i]; R[i] += level[k] * x.R[i]; }
  // below `highpass` there is pressure but no sound: two poles
  if (highpass > 0) for (const x of [L, R]) {
    const w = Math.tan(Math.PI * highpass / sr), k = 1 / (1 + Math.SQRT2 * w + w * w), a1 = 2 * (w * w - 1) * k, a2 = (1 - Math.SQRT2 * w + w * w) * k;
    for (let i = 0, x1 = 0, x2 = 0, y1 = 0, y2 = 0; i < n; i++) { const y = k * (x[i] - 2 * x1 + x2) - a1 * y1 - a2 * y2; x2 = x1; x1 = x[i]; y2 = y1; y1 = y; x[i] = y; }
  }
  if (mic) for (const x of [L, R]) {
    // the capsule's low cut, then the flattening, then the recorder's own coupling
    const top = 2e-5 * 10 ** (mic.max / 20), w = Math.tan(Math.PI * mic.lowcut / sr), k = 1 / (1 + Math.SQRT2 * w + w * w), a1 = 2 * (w * w - 1) * k, a2 = (1 - Math.SQRT2 * w + w * w) * k, c = Math.exp(-2 * Math.PI * 30 / sr);
    for (let i = 0, x1 = 0, x2 = 0, y1 = 0, y2 = 0, was = 0, out = 0; i < n; i++) {
      const y = k * (x[i] - 2 * x1 + x2) - a1 * y1 - a2 * y2; x2 = x1; x1 = x[i]; y2 = y1; y1 = y;
      const flat = top * Math.tanh(y / top); out = c * (out + flat - was); was = flat; x[i] = out;
    }
  }
  const peak = Math.max(peakOf(L), peakOf(R), 1e-12);
  // the recorder: its gain follows how loud it has just been, down at once and back up over `release`,
  // by at most `overload`. Both ears ride together. Nothing is bent: it is a hand on a fader.
  if (overload > 0) {
    const floor = 10 ** (-overload / 20), fall = Math.exp(-1 / (release * sr));
    for (let i = 0, env = 0; i < n; i++) { env = Math.max(Math.abs(L[i]), Math.abs(R[i]), env * fall); const g = (1 + floor) / (env / peak + floor); L[i] *= g; R[i] *= g; }
  }
  const out = Math.max(peakOf(L), peakOf(R), 1e-12);
  if (normalize) for (const x of [L, R]) for (let i = 0; i < n; i++) x[i] /= out;
  const mono = new Float32Array(n); for (let i = 0; i < n; i++) mono[i] = .5 * (L[i] + R[i]);
  const ref = kinneyGraham(wave.z), tally = (rows) => { const m = {}; for (const r of rows) { const k = r.thing ?? r; m[k] ??= { things: 0, pieces: 0 }; m[k].things++; m[k].pieces += r.pieces ?? 0; } return m; };
  const kinds = {}; for (const e of wrecked.events) kinds[e.kind] = (kinds[e.kind] ?? 0) + 1;
  return { sr, L, R, mono, layers, onset: Math.round(lead * sr), report: {
    kg, metres, scene: typeof scene === "string" ? scene : "given", seconds: +(n / sr).toFixed(2), scaledDistance: +wave.z.toFixed(2), probe: wave.probe, lengthened: +wave.stretch.toFixed(3), closerThanTheSolve: wave.inside,
    shock: { arrivesMs: +(wave.arrival * 1e3).toFixed(1), peakPa: Math.round(wave.peak), peakDbSpl: dB(wave.peak / 2e-5), kinneyGrahamPa: Math.round(ref.peak), positiveMs: +(wave.positive * 1e3).toFixed(2), kinneyGrahamMs: +(ref.positive * Math.cbrt(kg) * 1e3).toFixed(2) },
    things: made.things.length, brokenByTheBlast: tally(wrecked.log.broken), thrown: tally(wrecked.log.thrown), shaken: tally(wrecked.log.shaken), letGoLater: tally(wrecked.log.loosened), brokenByABlow: tally(wrecked.log.hitBroken), brokenLanding: tally(wrecked.log.landedBroken), vented: tally(wrecked.log.vented), grains: wrecked.bodies.filter((b) => b.grain).length, whooshing: dry.whooshed, piecesMeetingPieces: wrecked.log.met, discsWobbledDown: wrecked.log.settled,
    blasts: wrecked.blasts.length, blastsAtS: wrecked.blasts.slice(0, 40).map((b) => +b.t.toFixed(2)), setOff: tally(wrecked.log.setOff), thrownAgain: wrecked.log.thrownAgain,
    microphone: micMoves ?? "still", microphoneEndsM: path ? here(begin + total).map((v, i) => +(v - listener[i]).toFixed(2)) : null,
    pieces: wrecked.bodies.length, moments: kinds, lastCollisionS: +last.toFixed(2), ringing: dry.voiced,
    place: { echoes: place.arrivals, againstTheDirectDb: +(10 * Math.log10(place.total + 1e-12)).toFixed(1), ringsForS: place.decay, bounces: place.bounced },
    fire: fire && { ...fire, events: undefined, fuelKg: burning },
    peaksPa: Object.fromEntries(Object.entries(pascals).map(([k, v]) => [k, +v.toPrecision(3)])), againstTheBlastDb: Object.fromEntries(Object.entries(pascals).map(([k, v]) => [k, dB(v / (pascals.blast || 1e-12))])),
    peakPa: +peak.toPrecision(4), overloadDb: overload, mic,
  } };
}
