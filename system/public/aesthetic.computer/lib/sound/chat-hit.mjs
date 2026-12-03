// AeCo_chat_1 is a 184 ms stereo strike. Its body is near F4 (350 Hz);
// the brightest burst, near 7.35 kHz, arrives 77 ms into the sample.
const bodyHz = 349.23;

export function chatHit(text, { tone, pan, strength = 1 } = {}) {
  const line = typeof text === "string" ? text.trimEnd() : "";
  const length = Math.min(line.length / 80, 1);
  let semitones = 0, cutoff = 2200, ring = 0.23 + length * 0.06;
  const hit = { ui: true, attack: 0.004, decay: 0.76 - length * 0.18, volume: 0.78 };
  if (/[?？]$/u.test(line)) {
    semitones = 4;
    cutoff = 3100;
    ring = 0.30;
    hit.attack = 0.012;
  } else if (/[!！]$/u.test(line)) {
    semitones = 2;
    cutoff = 3900;
    ring = 0.18;
    hit.decay = 0.9;
    hit.volume = 0.88;
  } else if (/(?:\.{3}|…)$/u.test(line)) {
    semitones = -3;
    cutoff = 1600;
    ring = 0.35;
    hit.attack = 0.035;
    hit.decay = 0.36;
    hit.volume = 0.72;
  }
  const touch = Number.isFinite(strength) ? Math.max(0, Math.min(1, strength)) : 1;
  const pitch = Number.isFinite(tone) && tone > 0 ? tone / bodyHz : 2 ** (semitones / 12);
  hit.speed = Math.max(0.5, Math.min(2, pitch)) * 2 ** ((Math.random() - 0.5) / 48);
  if (Number.isFinite(pan)) hit.pan = Math.max(-1, Math.min(1, pan));
  hit.volume *= touch;
  hit.body = { hz: bodyHz * hit.speed, cutoff: cutoff * (0.55 + 0.45 * touch), ring };
  return hit;
}
