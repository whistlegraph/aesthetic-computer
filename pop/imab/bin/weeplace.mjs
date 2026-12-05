// weeplace.mjs — re-placing the score's events near and around one another, bar by bar
// (@jeffrey 2026-12-04: "can we 'replace' or 'weeplace' which shifts things near or
// around one another, or considers parametric values … the overall sound of the mix per
// bar … how we can complect it, and harmonize and bring things together for the moment").
//
// hitbaker writes every event as a score line (`put bus smp t g`, `putf … t g …`,
// `hduck t depth tau`). weeplace reads those lines after the composition is written and
// before the C engine plays them, and moves each event by the relationships of its bar:
//
//   POCKET    the drums are the grid. The band sits LEAN(section) ms off them — behind in
//             the verses, on them in the choruses, ahead in the builds, lazy in the bedroom.
//             Each band voice keeps its own humanizing; only its bar's mean moves. Guitars
//             move as a pair (gtrR stays its 10 ms Haas behind gtrL); the piano's hduck
//             lines move with its strikes.
//   INTERLOCK colour voices that land on a piano strike step to the next sixteenth, so
//             they weave between the hammers instead of doubling them.
//   ROOM      a sung bar crowded with pulse voices brings the pulse down together.
//   DOUBLES   a shaker striking with the hat steps back.
//   ARRIVE    the pulse fades in across the first pass rather than landing all at once.
//   STOPS     the band drops out for the beat before each door a new voice comes in on.
//
// Pure: lines in, lines out, plus a report. `--no-weeplace` on hitbaker skips it.

export const GROUPS = {
  drums: ["kick", "back", "hat", "open", "brush", "shakl", "shakr", "crash"],
  band: ["keys", "bass", "gtrL", "gtrR"],
  colour: ["glock", "xylo", "bell", "horn"],
  pulse: ["hat", "open", "brush", "shakl", "shakr"],
};

// the parameters, by section; ms > 0 is behind the drums
export const DEFAULTS = {
  lean: { chorus0: null, verse1: 6, pre1: -6, chorus1: 0, verse2: 6, pre2: -8, chorus2: 0, break: -4, finale: -2, peel: 10 },
  bedroomFrom: 92, bedroomLean: 10,
  interlockWindow: 0.012,
  roomVoices: 3, room: 0.8,                // a sung bar with ≥3 pulse voices: pulse × 0.8
  doubleWindow: 0.012, double: 0.6,
  // ARRIVE: the pulse comes in over the first pass instead of all at once on the drop
  // (barsound: brightness jumped 1 kHz → 4.5 kHz at bar 8) — × from → 1 over these bars
  arrive: { from: 8, to: 16, gain: 0.75 },   // the march already brought the hats in
  // STOPS: the band holds its breath for the beat before a door, so a new voice lands in
  // the open (the voices, the call and the butters keep going through it)
  stops: [24, 76, 84], stopKeep: /^(vox|harm|room|adL|adR|halo)/,
};

export function weeplace(lines, { BAR, SEC, sungBar, params = {} }) {
  const P = { ...DEFAULTS, ...params, lean: { ...DEFAULTS.lean, ...(params.lean || {}) } };
  const S = BAR / 16, barOf = (t) => Math.floor(t / BAR + 1e-9);
  const ev = lines.map((line, i) => {
    const f = line.split(" ");
    if (f[0] === "put" || f[0] === "putf") return { i, f, bus: f[1], t: +f[3], ti: 3, gi: 4 };
    if (f[0] === "hduck") return { i, f, bus: "hduck", t: +f[1], ti: 1, gi: -1 };
    return null;
  }).filter(Boolean);
  const byBarBus = new Map();
  for (const e of ev) {
    const k = `${barOf(e.t)}:${e.bus}`;
    if (!byBarBus.has(k)) byBarBus.set(k, []);
    byBarBus.get(k).push(e);
  }
  const report = { pocket: 0, interlock: 0, room: 0, doubles: 0, bars: [] };
  const offGrid = (t) => t - Math.round(t / S) * S;
  const meanOff = (es) => es.reduce((a, e) => a + offGrid(e.t), 0) / Math.max(1, es.length);
  const nBars = Math.max(...ev.map((e) => barOf(e.t))) + 1;

  for (let bar = 0; bar < nBars; bar++) {
    const sec = SEC(bar);
    const lean = bar >= P.bedroomFrom ? P.bedroomLean : P.lean[sec];
    const get = (bus) => byBarBus.get(`${bar}:${bus}`) || [];
    const row = { bar, sec, lean, moved: 0 };

    // POCKET
    if (lean != null) {
      const shift = (es, by) => { for (const e of es) { e.t += by; row.moved++; report.pocket++; } };
      const keys = get("keys");
      if (keys.length) { const by = lean / 1000 - meanOff(keys); shift(keys, by); shift(get("hduck"), by); }
      const bass = get("bass");
      if (bass.length) shift(bass, lean / 1000 - meanOff(bass));
      const gl = get("gtrL");
      if (gl.length) { const by = lean / 1000 - meanOff(gl); shift(gl, by); shift(get("gtrR"), by); }
    }

    // INTERLOCK
    const keyT = get("keys").map((e) => e.t).sort((a, b) => a - b);
    const onKey = (t) => keyT.some((k) => Math.abs(k - t) < P.interlockWindow);
    for (const bus of GROUPS.colour) for (const e of get(bus)) {
      if (!onKey(e.t)) continue;
      let t = e.t + S;
      if (onKey(t)) t = e.t - S;
      if (onKey(t)) continue;
      e.t = t; row.moved++; report.interlock++;
    }

    // ROOM
    const pulseOn = GROUPS.pulse.filter((b) => get(b).length);
    if (sungBar(bar) && pulseOn.length >= P.roomVoices) {
      for (const b of pulseOn) for (const e of get(b)) { e.g = (e.g ?? +e.f[e.gi]) * P.room; report.room++; }
      row.room = pulseOn.length;
    }

    // ARRIVE
    const A = P.arrive;
    if (A && bar >= A.from && bar < A.to) {
      const k = A.gain + (1 - A.gain) * (bar - A.from) / (A.to - A.from);
      for (const b of GROUPS.pulse) for (const e of get(b)) { e.g = (e.g ?? +e.f[e.gi]) * k; report.arrive = (report.arrive || 0) + 1; }
    }

    // DOUBLES
    const hatT = [...get("hat"), ...get("open")].map((e) => e.t);
    for (const b of ["shakl", "shakr"]) for (const e of get(b))
      if (hatT.some((h) => Math.abs(h - e.t) < P.doubleWindow)) { e.g = (e.g ?? +e.f[e.gi]) * P.double; report.doubles++; }

    report.bars.push(row);
  }

  // SWING (@jeffrey 2026-12-04: "can we add some swing"): every struck event on the second
  // sixteenth of an eighth waits 22% of a sixteenth (about 56% swing) — drums, band and
  // colour together so they swing as one band — from the drop to the room (the waltz is
  // in its own time; the club, from 84, stays straight)
  // FORWARD (@jeffrey: "more forward pressure and air to the drums"): the kit plays 5 ms
  // ahead of the band, and the hats, shakers and brushes come up a little
  for (const e of ev) {
    const bar = barOf(e.t);
    const grp = GROUPS.drums.includes(e.bus) || GROUPS.band.includes(e.bus) || GROUPS.colour.includes(e.bus);
    if (!grp || e.gi < 0) continue;
    // (@jeffrey, hearing it: "i don't like how the rhythm starts swinging by 0:42, it kind of
    // feels weird" — so the swing is off; the song powers through instead, see THE RPM)
    if (P.swing && bar >= 8 && bar < 84) {
      const ph = (e.t / S) % 2;
      if (Math.abs(ph - 1) < 0.25) { e.t += 0.22 * S; report.swing = (report.swing || 0) + 1; }
    }
    if (GROUPS.drums.includes(e.bus) && bar < 100) {
      // WITH THE PIANO (@jeffrey 2026-12-05, hearing the hats brought up: "the hats / ticks
      // come in a bit soon … don't feel aligned with the piano"): the kit's 5 ms forward
      // and the piano's lean behind it put every tick 10-12 ms ahead of the hammers. With
      // pulseWithBand the kick and backbeat keep their push; the hats, shakers and brushes
      // take the piano's pocket instead — the bar's lean, and a little into its strum
      if (P.pulseWithBand && GROUPS.pulse.includes(e.bus)) {
        const lean = bar >= P.bedroomFrom ? P.bedroomLean : P.lean[SEC(bar)];
        e.t += (lean ?? 0) / 1000 + (P.pulseInto ?? 0);
      } else e.t -= 0.005;
      if (GROUPS.pulse.includes(e.bus)) e.g = (e.g ?? +e.f[e.gi]) * 1.18;
    }
  }

  // HUMAN (@jeffrey 2026-12-04: "humanize everything … like a live set"): every struck event
  // — drums, band, colour — a few ms early or late and a little louder or softer, its own
  // small amount each time (a fixed hash, so a bake is repeatable). The voices are takes and
  // keep their time; the hammers' duck lines move with nothing.
  const hum = (i, k) => { const x = Math.sin(i * 12.9898 + k * 78.233) * 43758.5453; return (x - Math.floor(x)) * 2 - 1; };
  const HUMAN = { drums: [0.004, 0.12], band: [0.006, 0.08], colour: [0.008, 0.12] };
  for (const e of ev) {
    const g = GROUPS.drums.includes(e.bus) ? "drums" : GROUPS.band.includes(e.bus) ? "band" : GROUPS.colour.includes(e.bus) ? "colour" : null;
    if (!g || e.gi < 0) continue;
    const [dt, dg] = HUMAN[g];
    e.t += dt * hum(e.i, 1);
    e.g = (e.g ?? +e.f[e.gi]) * (1 + dg * hum(e.i, 2));
    report.human = (report.human || 0) + 1;
  }

  // STOPS
  for (const door of P.stops || []) {
    const t1 = door * BAR - 0.004, t0 = t1 - BAR / 4;
    for (const e of ev) if (e.bus !== "hduck" && !P.stopKeep.test(e.bus) && e.t >= t0 && e.t < t1) { e.g = 0; report.stops = (report.stops || 0) + 1; }
  }

  const out = lines.slice();
  for (const e of ev) {
    e.f[e.ti] = Math.max(0, e.t).toFixed(5);
    if (e.g != null) e.f[e.gi] = e.g.toFixed(5);
    out[e.i] = e.f.join(" ");
  }
  return { lines: out, report };
}
