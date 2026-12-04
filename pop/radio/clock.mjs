import { compileClockPattern } from "../teknull/bin/clock-offline-scheduler.mjs";
import { convertNotepatNotation } from "../../system/public/aesthetic.computer/lib/notepat-convert.mjs";
import Synth from "../../system/public/aesthetic.computer/lib/sound/synth.mjs";
import { encode } from "./transitions.mjs";

const rate = 44100;
const seconds = 24;
const waves = new Set(["sine", "square", "triangle", "sawtooth", "harp", "whistle", "noise-white"]);

export function clockScore(source) {
  if (typeof source !== "string" || !source.length || source.length > 10000)
    throw Error("Invalid clock source");
  if (/["*]/.test(source)) throw Error("Speech and mutating clocks need the live Clock player");
  // The offline scheduler expands section repetitions. Bound expansion before parsing.
  if ([...source.matchAll(/(\d+)>/g)].some(match => Number(match[1]) > 32))
    throw Error("Clock repeat count exceeds the radio excerpt limit");
  const score = compileClockPattern({ source: convertNotepatNotation(source), unitSec: .5 });
  if (!Number.isFinite(score.durationSec) || score.durationSec < .02 || !score.events.length ||
      score.events.some(n => !waves.has(n.waveType) || !Number.isFinite(n.frequency) || n.frequency <= 0))
    throw Error("This clock needs a sound outside the radio oscillator set, or contains no notes");
  return score;
}

export function renderClock(score) {
  // AC's AudioWorklet supplies this global to Synth in the browser.
  globalThis.sampleRate = rate;
  const mono = new Float32Array(seconds * rate);
  let work = 0;
  for (let start = 0; start < seconds; start += score.durationSec) {
    for (const event of score.events) {
      const offset = Math.round((start + event.startSec) * rate);
      if (offset >= mono.length) break;
      const duration = Math.min(mono.length - offset, Math.round(event.durationSec * rate));
      work += duration;
      if (work > mono.length * 32) throw Error("Clock exceeds 32 simultaneous voices on radio");
      const voice = new Synth({ id: offset, type: event.waveType, options: { tone: event.frequency },
        duration, attack: Math.min(220, duration / 4), decay: Math.min(2205, duration / 3),
        volume: event.velocity, pan: 0 });
      for (let i = 0; i < duration; i++) mono[offset + i] += voice.next(0);
    }
  }
  let peak = 0;
  for (const sample of mono) peak = Math.max(peak, Math.abs(sample));
  if (!Number.isFinite(peak) || peak <= 0) throw Error("Clock rendered silence");
  const pcm = new Int16Array(mono.length * 2);
  for (let i = 0; i < mono.length; i++) {
    const edge = Math.min(1, i / 220, (mono.length - 1 - i) / 1102);
    pcm[2 * i] = pcm[2 * i + 1] = Math.round(24000 * mono[i] * edge / peak);
  }
  return encode(pcm);
}
