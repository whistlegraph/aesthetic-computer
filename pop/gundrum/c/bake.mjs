// Keep the hand on the JS side. Each row names a resolved sound, in playing order.
// One bank goes with the score so it travels without a checkout or a decoder.
import { openSync, closeSync, writeFileSync, writeSync, readFileSync } from "node:fs";
import { resolve } from "node:path";

export function bake(file, song) {
  const { N, SR, BPM, BAR, STEP, END, RELEASE, STORY, KIT, SUB_LEVEL, DRIVE, TARGET, events,
    dynSteps, dynDb, movements, shots, stage, midChords, LANE, grenade, whole } = song;
  const rows = [], samples = new Map(), anchors = new Map(), placed = {};
  function row(...cols) {
    if (cols.some((v) => typeof v !== "string" && !Number.isFinite(v))) throw new Error("bad event " + cols.join(" "));
    rows.push(cols.join(" "));
  }
  function sample(y) {
    if (!samples.has(y)) samples.set(y, samples.size);
    return samples.get(y);
  }
  const here = (e) => Math.round(e.time * SR), hz = (m) => 440 * 2 ** ((m - 69) / 12);
  const byVoice = Object.groupBy(events, (e) => e.voice);
  const mine = (name) => byVoice[name] ?? [];
  row("song", N, SR, BPM, Math.round(END * STEP * SR), +RELEASE, DRIVE, TARGET, +STORY);
  if (song.ending) row("cut", song.frames, sample(song.ending));
  dynSteps.forEach((step, i) => row("dyn", step, dynDb[i]));
  movements.forEach((m, i) => {
    const wet = RELEASE ? ({ intro: .75, break: 1, outro: 1 }[m.kind] ?? .5) : [.75, .34, 1, .34, .34, 1, .34][i];
    row("section", m.start, m.bars, wet);
  });
  for (const e of mine("kick")) row("beat", here(e), e.vel, +(e.form === "drums"));
  if (song.sidechain) row("sidechain", sample(song.sidechain.depth), song.sidechain.ahead);

  function bus(key, level, pan = 0, dist = 0, wet = 0, hall = 0) {
    const delay = Math.round(Math.max(2, 22 - 3 * dist) * SR / 1000), send = wet * (.6 + .25 * dist);
    placed[key] = key === "kick" || key === "sub" ? { pan, dist, dry: true }
      : { pan, dist, wet: +send.toFixed(3), hall, preDelayMs: +(delay / SR * 1000).toFixed(1) };
    // At 7500 Hz the two exp functions differ by one bit. One sample
    // in the bell reaches the room, then the CD's quantizer. Keep
    // that pole as printed on the two numbered masters.
    const printed = song.STORY && key === "bell" && dist === 3.5 && (song.take === "v10" || song.take === "v11");
    const pole = printed ? .37465573890455778 : Math.exp(-2 * Math.PI * (18000 / (1 + dist / 2.5)) / SR);
    row("bus", key, level, pan, dist, send, hall, delay, pole);
  }
  function play(e) {
    const { y, lead, pan, fade = 0 } = shots.get(e);
    row("play", sample(y), here(e), lead, pan, e.vel, fade, e.time);
  }
  for (const [key, k] of Object.entries(KIT)) {
    bus(key, k.level, k.pan, k.dist, k.wet, .02 * Math.max(0, k.dist - 1));
    mine(key).forEach(play);
  }
  bus("sub", SUB_LEVEL);
  for (const e of mine("sub")) row("sub", here(e), Math.round(e.len * STEP * SR), hz(e.midi), e.vel);

  function piano(e) {
    const on = here(e), held = Math.round(e.len * STEP * SR);
    if (process.env.GUNDRUM_KEYS === "epiano") return row("ep", on, held, hz(e.midi), e.vel);
    const a = Math.min(96, Math.max(21, 21 + 3 * Math.round((e.midi - 21) / 3)));
    if (!anchors.has(a)) {
      const raw = readFileSync(resolve(LANE, "../../fedac/native/samples/piano", a + ".raw"));
      const x = new Float32Array(raw.buffer, raw.byteOffset, raw.length / 4);
      let peak = 1e-9;
      for (let i = 0; i < x.length; i++) peak = Math.max(peak, Math.abs(x[i]));
      anchors.set(a, { id: sample(x), peak });
    }
    const { id, peak } = anchors.get(a), w = Math.min(1.3, e.vel);
    const open = 1 - Math.exp(-2 * Math.PI * Math.min(20000, 2400 + 15000 * w ** 1.3) / SR);
    const angle = (1 + Math.max(-.5, Math.min(.5, (e.midi - 66) / 34))) * Math.PI / 4;
    row("key", id, on, held, 2 ** ((e.midi - a) / 12), w ** 1.75 / peak, open, Math.cos(angle), Math.sin(angle));
  }
  function sines(key) {
    const lines = Object.values(Object.groupBy(mine(key), (e) => e.line));
    lines.forEach((notes, i) => {
      notes.sort((a, b) => a.time - b.time);
      const pan = key === "pad" ? [-.55, .55, -.2, .25][i % 4] : stage("hi", notes[0].step, .3);
      const last = notes.at(-1), tail = key === "pad" ? 2.8 : .3;
      row("line", pan, Math.min(N, here(last) + Math.round((last.len * STEP + 8 * tail) * SR)), notes.length);
      for (const e of notes) row(".", here(e), e.midi, e.vel, Math.round(e.len * STEP * .94 * SR));
    });
  }
  function mid({ notes, gate = 0, pan, gain = 1 }) {
    const phrases = [];
    for (const e of notes.slice().sort((a, b) => a.time - b.time)) {
      const prev = phrases.at(-1)?.at(-1);
      if (prev && e.time - (prev.time + Math.min(prev.len * STEP, .6)) < .18) phrases.at(-1).push(e);
      else phrases.push([e]);
    }
    for (const ph of phrases) {
      const last = ph.at(-1), avg = ph.reduce((t, e) => t + e.midi, 0) / ph.length;
      const p = pan ?? Math.max(-.95, Math.min(.95, stage("mid", ph[0].step, -.2) + (avg - 67) / 60));
      row("phrase", song.sidechain ? p * .16 : p, here(last) + Math.round(Math.min(last.len * STEP, .6) * SR), ph.length, gain);
      for (const e of ph) row(".", here(e), e.midi, e.vel, Math.ceil(e.len * STEP * gate * SR));
    }
  }

  bus("implode", -21, 0, 0, .2, .25);
  for (const e of mine("implode")) row("swell", sample(grenade), here(e), Math.round(e.dur * SR), +(e.kind === "spiral"));
  // The lid takes the grand's place in the seven stems.
  if (song.CAN_FIRST) {
    bus("keys", -18.5, 0, 0, .08, .09);
    placed.pluck = placed.keys;
    delete placed.keys;
    mine("pluck").forEach(play);
  } else {
    bus("keys", -15.5, 0, 0, .2, .22);
    mine("keys").forEach(piano);
  }
  bus("bite", -24, .1, 1.2, .14, .08);
  for (const e of mine("bite")) row("bite", here(e), e.pan, e.vel, e.vowel % 4, Math.round(SR / hz(e.midi)));
  bus("drink", -25, 0, 1.2, .15, .08);
  mine("drink").forEach(play);
  if (RELEASE) bus("stamp", -14, 0, 4.5, .35, .35);
  else bus("stamp", -15, 0, 2.2, .45, .1);
  mine("stamp").forEach(play);
  if (song.VOX) {
    bus("vox", -17.5, 0, .45, .1, .075);
    mine("vox").forEach(play);
  }
  bus("pop", -21, 0, 3, .3, .3);
  for (const e of mine("pop")) row("pop", here(e), e.pan, e.vel, hz(e.midi));
  bus("mid", RELEASE ? -17.5 : -19, -.2, 2.2, .25, .12);
  mid({ notes: mine("mid") });
  midChords.forEach(mid);
  bus("hi", RELEASE ? -16.5 : -18, .3, RELEASE ? 2 : 3, 0, .3);
  sines("hi");
  bus("pad", RELEASE ? -17.8 : -18, 0, 4, 0, .4);
  sines("pad");
  bus("bell", RELEASE ? -18 : -18.5, 0, RELEASE ? 3.5 : 5, 0, .5);
  mine("bell").forEach(play);
  bus("boom", -22);
  placed.boom = mine("boom").map((e) => ({ at: +e.time.toFixed(2), ...e.boom }));
  for (const e of mine("boom")) {
    const { pan, travel = 0, dist, layers, drop } = e.boom, [from, to] = Array.isArray(pan) ? pan : [pan, pan];
    row("boom", here(e), from, to, travel, dist, e.vel, +!!drop,
      ...layers.flatMap((g) => [sample(whole(g)), g.startsWith("distant") ? .7 : 1]));
  }
  for (const v of Object.keys(byVoice)) if (!(v in placed)) throw new Error("no player for " + v);
  const bank = openSync(file + ".f32", "w");
  try {
    // One 5.1 Hz wheel drives every long line. V8 and libm disagree by a
    // last bit on some sines, enough to drift over eighty bars of portamento.
    const wheel = new Float64Array(N + 1);
    for (let i = 1; i <= N; i++) wheel[i] = Math.sin(2 * Math.PI * 5.1 * i / SR);
    for (const y of [wheel, ...samples.keys()]) {
      const b = Buffer.from(y.buffer, y.byteOffset, y.byteLength);
      for (let i = 0; i < b.length;) i += writeSync(bank, b, i, b.length - i);
    }
  } finally { closeSync(bank); }
  const index = [...samples.keys()].map((x, id) => `smp ${id} ${x.length}`);
  writeFileSync(file, ["wheel " + (N + 1), ...index, ...rows].join("\n") + "\n");
  return placed;
}
