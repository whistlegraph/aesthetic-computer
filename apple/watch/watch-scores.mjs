// Only the bundled AC modules are executable. Network clocks are notation strings.
import { songs } from "./song.mjs";
import { compileClockPattern } from "./clock-offline-scheduler.mjs";
import { convertNotepatNotation } from "./notepat-convert.mjs";

globalThis.console = { log() {}, warn() {}, error() {}, debug() {} };
globalThis.watchSongs = () => Object.entries(songs).map(([id, song]) => ({
  ...song, id, notes: song.notes.map(note => {
    const [, letter, sharp, octave] = /^([A-G])(#?)([0-9]?)$/.exec(note);
    return 12 * (1 + Number(octave || 4)) + { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 }[letter] + Number(!!sharp);
  }),
}));
globalThis.watchClock = source => {
  if (source.length > 4096 || /["*&]/.test(source) || [...source.matchAll(/(\d+)>/g)].some(m => Number(m[1]) > 32)) {
    throw Error("This clock needs the full AC player.");
  }
  const { durationSec, events } = compileClockPattern({source: convertNotepatNotation(source), unitSec: 0.5});
  const supported = new Set(["square", "triangle", "sine", "noise-white", "sawtooth"]);
  if (!Number.isFinite(durationSec) || durationSec > 120 || events.length > 2048 ||
      events.some(e => !supported.has(e.waveType) || !(e.frequency > 0))) {
    throw Error("This clock needs the full AC player.");
  }
  if (!events.length) throw Error("This clock has no sounding notes.");
  const widths = new Map();
  for (const event of events) {
    widths.set(event.sequenceIndex, Math.max(widths.get(event.sequenceIndex) || 1, event.trackIndex + 1));
  }
  return {durationSec, events: events.map(e => ({
    startSec: e.startSec, durationSec: e.durationSec, timelineDurationSec: e.timelineDurationSec,
    frequency: e.frequency, velocity: e.velocity, waveType: e.waveType, struck: e.struck,
    midi: e.midi, track: e.trackIndex, tracks: widths.get(e.sequenceIndex),
  }))};
};
