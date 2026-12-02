// AC delivery words. Numeric values are provider settings, not playback gain.
export const voiceMoods = Object.freeze({
  plain:   { cue: "",             stability: 0.65, style: 0.15, speed: 1 },
  whisper: { cue: "[whispers]",   stability: 0.55, style: 0.35, speed: 0.86 },
  scream:  { cue: "[screaming]",  stability: 0,    style: 1,    speed: 1 },
  curious: { cue: "[curiously]",  stability: 0.4,  style: 0.55, speed: 1.04 },
  sleepy:  { cue: "[sleepily]",   stability: 0.7,  style: 0.25, speed: 0.78 },
});

export function glyphName(value) {
  if (typeof value !== "string" && typeof value !== "number") return null;
  const glyph = String(value);
  if (!/^[a-z0-9]$/i.test(glyph)) return null;
  return /^[0-9]$/.test(glyph)
    ? ["zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine"][Number(glyph)]
    : ["ay", "bee", "see", "dee", "ee", "eff", "gee", "aitch", "eye", "jay", "kay", "el", "em", "en", "oh", "pee", "cue", "ar", "ess", "tee", "you", "vee", "double you", "ex", "why", "zee"][glyph.toUpperCase().charCodeAt(0) - 65];
}

export function soundClockGlyph(speak, waveType, hz, milliseconds, volume, preloadOnly = false, deadline = Date.now() + Math.min(80, milliseconds / 2), at) {
  const [, glyph, mood] = waveType.split(":");
  const midi = Math.round(69 + 12 * Math.log2(hz / 440));
  if (!(midi >= 36 && midi <= 95)) return;
  const length = Math.max(250, Math.min(4000, Math.round(milliseconds)));
  speak?.(glyph, "neutral:0", "cloud", {
    provider: "jeffrey", mood, tag: "clock", glyph: true, singMidi: midi,
    singMilliseconds: length, singGate: Math.min(1, milliseconds / length),
    volume, skipCompleted: true, preloadOnly, deadline, at,
  });
}
