// An impulse rocks a loose cover into a tray. The tray lifts loose washers;
// each landing drives the tray again. Travel and impulse are in synth units.
export function rattleTray(mid, side, sr, start, kick, seed, material = "tray", onset = start) {
  if (kick <= 0) return;
  function random() {
    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    return seed / 0x100000000;
  }
  function strike(time, hz, decay, gain, pan) {
    const first = Math.round(time * sr);
    const end = Math.min(mid.length, first + Math.ceil(decay * 7 * sr));
    const loss = Math.exp(-1 / (decay * sr));
    const angle = 2 * Math.PI * hz / sr;
    const a = 2 * loss * Math.cos(angle), b = -loss * loss;
    let y = 0, prev = -gain * Math.sin(angle);
    for (let i = first; i < end; i++) {
      const next = a * y + b * prev;
      mid[i] += next;
      side[i] += pan * next;
      prev = y;
      y = next;
    }
  }

  const contact = start + 0.065 / kick;
  if (material !== "tray") {
    // A common low mode carries on small speakers through two upper partials.
    // The two rough edges arrive later and decorrelate as the sheet flexes.
    const first = Math.round(onset * sr);
    let airL = 0, airR = 0, phase = 0;
    const wide = material === "pipes" ? 0.48 : 0.72;
    for (let i = first; i < mid.length; i++) {
      const t = (i - first) / sr;
      const envelope = Math.min(1, t / 0.026) * Math.exp(-t / wide);
      phase += 2 * Math.PI * (48 + 48 * Math.exp(-t / 0.18)) / sr;
      const body = Math.sin(phase) + 0.72 * Math.sin(2 * phase) + 0.38 * Math.sin(3 * phase);
      const spread = 1 - Math.exp(-Math.max(0, t - 0.045) / 0.12);
      airL += 0.13 * (random() * 2 - 1 - airL);
      airR += 0.19 * (random() * 2 - 1 - airR);
      const rub = 1.2 * Math.tanh(1.8 * (body + 1.7 * airL));
      const rasp = 1.2 * Math.tanh(1.9 * (Math.sin(phase * 2.027) + 2.2 * airR));
      const gain = kick * envelope;
      mid[i] += gain * (1.65 * body + spread * (rub + rasp) * 0.5);
      side[i] += gain * spread * (rasp - rub) * 0.8;
    }
    if (material === "pipes") {
      let hit = contact;
      for (let swing = kick, n = 0; swing > 0.12; swing *= 0.68, n++) {
        const pan = n % 2 ? 0.86 : -0.8;
        const pitch = n % 2 ? 321 : 237;
        strike(hit, pitch, 0.21, 0.85 * swing, pan);
        strike(hit, pitch * 2.76, 0.09, 0.36 * swing, pan);
        hit += 0.19 + 0.09 * (1 - swing);
      }
    } else {
      let hit = contact;
      for (let lift = kick; lift > 0.08; lift *= 0.53) {
        hit += 2 * lift / 9.81;
        strike(hit, 127, 0.12, lift, -0.24);
        strike(hit, 515, 0.043, 0.52 * lift, 0.76);
      }
      for (let drop = kick; drop > 0.10; drop *= 0.75) {
        hit += 0.08 + 0.035 / drop;
        strike(hit, 570 + 850 * random(), 0.035, 0.36 * drop, 1.5 * random() - 0.75);
      }
    }
    return;
  }
  strike(contact, 143, 0.11, 0.65 * kick, -0.55);
  strike(contact, 492, 0.055, 0.22 * kick, -0.55);
  for (let k = 0; k < 7; k++) {
    const lift = kick * (0.45 + 1.55 * random());
    const note = 610 + 1700 * random();
    const pan = 0.85 * (2 * random() - 1);
    const bounce = 0.45 + 0.18 * random();
    let landing = contact;
    for (let speed = lift; speed > 0.13; speed *= bounce) {
      landing += 2 * speed / 9.81;
      strike(landing, note, 0.016, 0.19 * speed, pan);
      strike(landing, note * 1.61, 0.009, 0.085 * speed, pan);
      strike(landing, 264, 0.052, 0.14 * speed, 0.28);
    }
  }
}
