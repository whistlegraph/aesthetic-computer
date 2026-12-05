// pop/lib/material.mjs — a material for the master.
//
// The bell engine gives a strike a body (glass, bronze, steel, stone). This
// gives the whole record one: the last thing the mix passes through before
// the limiter, so every voice ends up made of the same stuff.
//
//   import { applyMaterial, MATERIALS } from "../../lib/material.mjs";
//   applyMaterial(mix, 48000, "tape");          // interleaved stereo Float32Array, in place
//   applyMaterial(mix, 48000, "tape", 0.6);     // amount 0..1 scales every trait
//
// A material is plain numbers — add one by adding an entry.

export const MATERIALS = {
  // Plastic tape: a type-I cassette on a consumer deck. The capstan is never
  // quite round (wow) and the tape chatters over the head (flutter); oxide
  // saturates softly and sooner in the highs; the head adds a bump near
  // 90 Hz and loses the top octave; the left and right tracks leak into each
  // other; and the tape itself hisses.
  tape: {
    wow: { hz: 0.55, cents: 5 }, flutter: { hz: 7.3, cents: 1.6 }, scrape: { hz: 0.11, cents: 2 },
    drive: 1.5, bias: 0.06, emphasisHz: 2600,
    bumpHz: 90, bumpDb: 2.2, topHz: 11500,
    crosstalk: 0.05, hissDb: -62, dropouts: 0.012,
  },
};

// Vinyl (2026-12-04, @jeffrey on imab: "let's bake it to a material … vinyl!"): a
// lacquer cut and a pressing played back. The cutter can't swing the stylus side to side
// for deep bass, so everything under ~150 Hz is cut in mono (the elliptical EQ); the
// lacquer saturates gently; the record is never quite centred, so the pitch swings once a
// turn (33⅓ rpm is 0.555 Hz); toward the label the groove is slower under the stylus and
// the top end goes (inner-groove loss); and the surface rumbles, hushes and crackles —
// small ticks a few times a second, a louder pop now and then.
MATERIALS.vinyl = {
  kind: "vinyl",
  wow: { hz: 0.555, cents: 3.5 }, monoBelowHz: 150, warmHz: 110, warmDb: 1.2,
  drive: 1.25, topHz: 17000, innerTopHz: 11500,
  surfaceDb: -64, rumbleDb: -58, ticksPerSec: 3, tickDb: -42, popsPerMin: 4, popDb: -30,
};

// a fine, sharp stylus on a fresh pressing (@jeffrey 2026-12-04: "the record resolution /
// needle should be sharp"): the top reaches 20 kHz and the inner groove keeps most of it,
// the lacquer drives less, the surface is quieter
MATERIALS["vinyl-sharp"] = { ...MATERIALS.vinyl, topHz: 20500, innerTopHz: 18500, drive: 1.12, surfaceDb: -68, tickDb: -46 };

// a compact disc, mastered in the '90s (@jeffrey 2026-12-04: "switch material from vinyl to CD,
// so it feels more 90s"): none of a record's wear — no wow, no surface, no lost top —
// but the format's own edges: the anti-alias brickwall just under 20 kHz (an 8-pole
// low-pass), the era's bright "smile" (+1.5 dB at 70 Hz, +2 dB above 10 kHz), the hard
// ceiling of an early digital limiter (a clip at 0.98, a little crunch on the peaks), and
// 16 bits with TPDF dither
MATERIALS.cd = { kind: "cd", brickHz: 19800, lowDb: 1.5, lowHz: 70, highDb: 2, highHz: 10000, ceiling: 0.98, bits: 16 };

function applyCD(buf, sr, M, amount) {
  const TAU = Math.PI * 2;
  const shelf = (f, db, high) => {
    const A = 10 ** (db * amount / 40), w = TAU * f / sr, c = Math.cos(w), al = Math.sin(w) / (2 * 0.7), s2 = 2 * Math.sqrt(A) * al;
    const [b0, b1, b2, a0, a1, a2] = high
      ? [A * ((A + 1) + (A - 1) * c + s2), -2 * A * ((A - 1) + (A + 1) * c), A * ((A + 1) + (A - 1) * c - s2), (A + 1) - (A - 1) * c + s2, 2 * ((A - 1) - (A + 1) * c), (A + 1) - (A - 1) * c - s2]
      : [A * ((A + 1) - (A - 1) * c + s2), 2 * A * ((A - 1) - (A + 1) * c), A * ((A + 1) - (A - 1) * c - s2), (A + 1) + (A - 1) * c + s2, -2 * ((A - 1) + (A + 1) * c), (A + 1) + (A - 1) * c - s2];
    return [b0 / a0, b1 / a0, b2 / a0, a1 / a0, a2 / a0];
  };
  const lowpass = (f, q) => { const w = TAU * f / sr, c = Math.cos(w), al = Math.sin(w) / (2 * q), a0 = 1 + al; return [(1 - c) / 2 / a0, (1 - c) / a0, (1 - c) / 2 / a0, -2 * c / a0, (1 - al) / a0]; };
  const chain = [shelf(M.lowHz, M.lowDb, false), shelf(M.highHz, M.highDb, true),
    ...[0.51, 0.6, 0.9, 2.56].map((q) => lowpass(M.brickHz, q))];   // 8th-order Butterworth
  const q = 2 ** (M.bits - 1);
  let seed = 0x1cd90;
  const rnd = () => { seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5; return (seed >>> 0) / 4294967296; };
  for (const ch of [0, 1]) {
    const z = chain.map(() => [0, 0, 0, 0]);
    for (let i = ch; i < buf.length; i += 2) {
      let x = buf[i];
      chain.forEach(([b0, b1, b2, a1, a2], k) => { const s = z[k], y = b0 * x + b1 * s[0] + b2 * s[1] - a1 * s[2] - a2 * s[3]; s[1] = s[0]; s[0] = x; s[3] = s[2]; s[2] = y; x = y; });
      x = Math.max(-M.ceiling, Math.min(M.ceiling, x));
      buf[i] = Math.round(x * q + (rnd() - rnd())) / q;
    }
  }
}

function applyVinyl(buf, sr, M, amount) {
  const n = buf.length >> 1, TAU = Math.PI * 2;
  const wA = (2 ** (M.wow.cents * amount / 1200) - 1) / (TAU * M.wow.hz) * sr, base = Math.ceil(wA) + 4;
  const RB = 1 << Math.ceil(Math.log2(base * 2 + 8)), mask = RB - 1, ring = [new Float32Array(RB), new Float32Array(RB)];
  const kM = 1 - Math.exp(-TAU * M.monoBelowHz / sr);
  const A = 10 ** (M.warmDb * amount / 40), w0 = TAU * M.warmHz / sr, al = Math.sin(w0) / (2 * 0.8);
  const a0 = 1 + al / A, b0 = (1 + al * A) / a0, b1 = -2 * Math.cos(w0) / a0, b2 = (1 - al * A) / a0, a1 = b1, a2 = (1 - al / A) / a0;
  const st = [0, 1].map(() => ({ x1: 0, x2: 0, y1: 0, y2: 0, lp1: 0, lp2: 0 }));
  const drive = 1 + (M.drive - 1) * amount, norm = 1 / Math.tanh(drive);
  const surf = 10 ** (M.surfaceDb / 20) * amount, rum = 10 ** (M.rumbleDb / 20) * amount;
  const tickP = M.ticksPerSec * amount / sr, popP = M.popsPerMin * amount / 60 / sr, tickA = 10 ** (M.tickDb / 20), popA = 10 ** (M.popDb / 20);
  let seed = 0x5ee7d15c, sl = 0, sr2 = 0, rl = 0, rr = 0, sideLow = 0, click = 0, clickL = 0, clickDecay = 0, clickSide = 0;
  const rnd = () => { seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5; return (seed >>> 0) / 4294967296; };
  for (let i = 0; i < n; i++) {
    const t = i / sr, into = i / n;
    const d = base + wA * Math.sin(TAU * M.wow.hz * t), di = Math.floor(d), fr = d - di;
    const top = M.topHz - (M.topHz - M.innerTopHz) * amount * into * into, kT = 1 - Math.exp(-TAU * top / sr);
    const x = [0, 1].map((ch) => { const r = ring[ch]; r[i & mask] = buf[i * 2 + ch]; return r[(i - di) & mask] * (1 - fr) + r[(i - di - 1) & mask] * fr; });
    // elliptical EQ: the side signal loses everything under monoBelowHz
    const mid = (x[0] + x[1]) / 2, side = (x[0] - x[1]) / 2;
    sideLow += kM * (side - sideLow);
    const s2 = side - sideLow * amount, ins = [mid + s2, mid - s2];
    const out = [0, 0];
    for (let ch = 0; ch < 2; ch++) {
      const s = st[ch];
      let v = b0 * ins[ch] + b1 * s.x1 + b2 * s.x2 - a1 * s.y1 - a2 * s.y2;
      s.x2 = s.x1; s.x1 = ins[ch]; s.y2 = s.y1; s.y1 = v;
      v = Math.tanh(v * drive) * norm;
      s.lp1 += kT * (v - s.lp1); s.lp2 += kT * (s.lp1 - s.lp2);
      out[ch] = s.lp2;
    }
    // the surface: hush (highish noise), rumble (very low), ticks and pops
    sl += 0.5 * (rnd() * 2 - 1 - sl); sr2 += 0.5 * (rnd() * 2 - 1 - sr2);
    rl += 0.0008 * (rnd() * 2 - 1 - rl); rr += 0.0008 * (rnd() * 2 - 1 - rr);
    if (clickL <= 0) {
      const u = rnd();
      if (u < popP) { click = popA * (0.6 + 0.4 * rnd()); clickL = Math.round(sr * 0.0015); clickDecay = 0.92; clickSide = rnd() * 2 - 1; }
      else if (u < popP + tickP) { click = tickA * (0.2 + 0.8 * rnd()); clickL = Math.round(sr * (0.0002 + 0.0006 * rnd())); clickDecay = 0.6; clickSide = rnd() * 2 - 1; }
    }
    let c = 0;
    if (clickL > 0) { c = click * (rnd() < 0.5 ? -1 : 1); click *= clickDecay; clickL--; }
    buf[i * 2] = out[0] + (rnd() * 2 - 1 - sl) * surf + rl * rum * 40 + c * (0.5 + 0.5 * clickSide);
    buf[i * 2 + 1] = out[1] + (rnd() * 2 - 1 - sr2) * surf + rr * rum * 40 + c * (0.5 - 0.5 * clickSide);
  }
  return buf;
}

export function applyMaterial(buf, sr, name = "tape", amount = 1) {
  const M = MATERIALS[name];
  if (!M) throw new Error(`material: unknown '${name}' (have ${Object.keys(MATERIALS).join(", ")})`);
  if (M.kind === "vinyl") return applyVinyl(buf, sr, M, amount);
  if (M.kind === "cd") return applyCD(buf, sr, M, amount);
  const n = buf.length >> 1, TAU = Math.PI * 2;
  // pitch deviation in cents → delay swing in samples
  const swing = (m) => (2 ** (m.cents * amount / 1200) - 1) / (TAU * m.hz) * sr;
  const wA = swing(M.wow), fA = swing(M.flutter), sA = swing(M.scrape);
  const base = Math.ceil(wA + fA + sA) + 4, RB = 1 << Math.ceil(Math.log2(base * 2 + 8)), mask = RB - 1;
  const ring = [new Float32Array(RB), new Float32Array(RB)];
  // head bump: one peaking biquad
  const A = 10 ** (M.bumpDb * amount / 40), w0 = TAU * M.bumpHz / sr, al = Math.sin(w0) / (2 * 0.9);
  const a0 = 1 + al / A, b0 = (1 + al * A) / a0, b1 = -2 * Math.cos(w0) / a0, b2 = (1 - al * A) / a0, a1 = b1, a2 = (1 - al / A) / a0;
  const st = [0, 1].map(() => ({ x1: 0, x2: 0, y1: 0, y2: 0, pre: 0, de: 0, lp1: 0, lp2: 0 }));
  const kE = 1 - Math.exp(-TAU * M.emphasisHz / sr), kT = 1 - Math.exp(-TAU * (M.topHz + (20000 - M.topHz) * (1 - amount)) / sr);
  const drive = 1 + (M.drive - 1) * amount, norm = 1 / Math.tanh(drive), xt = M.crosstalk * amount;
  const hiss = 10 ** (M.hissDb / 20) * amount;
  let seed = 0x7a9e5eed, hl = 0, hr = 0, drop = 1, dropTo = 1, dropLeft = 0;
  const rnd = () => { seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5; return (seed >>> 0) / 4294967296; };
  for (let i = 0; i < n; i++) {
    const t = i / sr;
    // the tape's speed is shared by both tracks, so one delay for both ears
    const d = base + wA * Math.sin(TAU * M.wow.hz * t) + fA * Math.sin(TAU * M.flutter.hz * t + 1.3) + sA * Math.sin(TAU * M.scrape.hz * t + 0.4);
    const di = Math.floor(d), fr = d - di;
    // brief oxide dropouts: the level dips for a few tens of milliseconds
    if (dropLeft-- <= 0) { dropTo = rnd() < M.dropouts * amount ? 0.55 + 0.3 * rnd() : 1; dropLeft = Math.floor(sr * (0.03 + 0.25 * rnd())); }
    drop += (dropTo - drop) * 0.002;
    const out = [0, 0];
    for (let ch = 0; ch < 2; ch++) {
      const r = ring[ch], s = st[ch];
      r[i & mask] = buf[i * 2 + ch];
      let x = r[(i - di) & mask] * (1 - fr) + r[(i - di - 1) & mask] * fr;
      const y = b0 * x + b1 * s.x1 + b2 * s.x2 - a1 * s.y1 - a2 * s.y2;
      s.x2 = s.x1; s.x1 = x; s.y2 = s.y1; s.y1 = y; x = y;
      // highs hit the oxide harder: lift them into the saturator, drop them back after
      s.pre += kE * (x - s.pre);
      const hot = x + (x - s.pre) * 0.9 * amount;
      const sat = (Math.tanh(hot * drive + M.bias * amount) - Math.tanh(M.bias * amount)) * norm;
      s.de += kE * (sat - s.de);
      x = sat - (sat - s.de) * (0.9 * amount / (1 + 0.9 * amount));
      s.lp1 += kT * (x - s.lp1); s.lp2 += kT * (s.lp1 - s.lp2);
      out[ch] = s.lp2 * drop;
    }
    hl += 0.35 * (rnd() * 2 - 1 - hl); hr += 0.35 * (rnd() * 2 - 1 - hr);
    buf[i * 2] = out[0] + out[1] * xt + (rnd() * 2 - 1 - hl) * hiss;
    buf[i * 2 + 1] = out[1] + out[0] * xt + (rnd() * 2 - 1 - hr) * hiss;
  }
  return buf;
}
