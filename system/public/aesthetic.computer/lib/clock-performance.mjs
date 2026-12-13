// Choose the next onset of this track on the UTC score, including its rests.
// Panes loaded on different beats can enter the same phrase immediately.
export function nextClockOnset(notes, beatMs, utc) {
  const period = notes.reduce((total, note) => total + note.duration * beatMs, 0);
  if (!(period > 0)) return {index:0, at:utc};
  let at = Math.floor(utc / period) * period;
  for (const [index, note] of notes.entries()) {
    if (at >= utc) return {index, at};
    at += note.duration * beatMs;
  }
  return {index:0, at};
}

// Closed-form damped spring in semitones, sampled on the simulation clock.
export function releasedClockBend(from, seconds) {
  if (seconds >= .9) return 0;
  return from * Math.exp(-11 * seconds) * (Math.cos(15 * seconds) + 11 / 15 * Math.sin(15 * seconds));
}

// Ease in log time so doubling and halving the tempo have the same feel.
export function releasedClockDivisor(from, home, seconds) {
  if (seconds >= .55) return home;
  const t = seconds * 18;
  return home * (from / home) ** ((1 + t) * Math.exp(-t));
}
