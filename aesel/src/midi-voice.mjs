// The typing voice and concert mode: General MIDI through midi-out.py.
// A terminal reports key presses and no releases, so a note sounds for a short
// while after the press, and a held key (its auto-repeat) keeps it going.
import { spawn } from "node:child_process";
import { fileURLToPath } from "node:url";
import { readFileSync, writeFileSync, mkdirSync } from "node:fs";
import { dirname, join } from "node:path";
import { configDir } from "./paths.mjs";

const worker = fileURLToPath(new URL("./midi-out.py", import.meta.url));

export const FAMILIES = ["Piano", "Chromatic Percussion", "Organ", "Guitar", "Bass", "Strings", "Ensemble", "Brass", "Reed", "Pipe", "Synth Lead", "Synth Pad", "Synth Effects", "Ethnic", "Percussive", "Sound Effects"];
export const PROGRAMS = ("Acoustic Grand Piano,Bright Acoustic Piano,Electric Grand Piano,Honky-tonk Piano,Electric Piano 1,Electric Piano 2,Harpsichord,Clavinet," +
  "Celesta,Glockenspiel,Music Box,Vibraphone,Marimba,Xylophone,Tubular Bells,Dulcimer," +
  "Drawbar Organ,Percussive Organ,Rock Organ,Church Organ,Reed Organ,Accordion,Harmonica,Tango Accordion," +
  "Nylon Guitar,Steel Guitar,Jazz Guitar,Clean Guitar,Muted Guitar,Overdriven Guitar,Distortion Guitar,Guitar Harmonics," +
  "Acoustic Bass,Finger Bass,Pick Bass,Fretless Bass,Slap Bass 1,Slap Bass 2,Synth Bass 1,Synth Bass 2," +
  "Violin,Viola,Cello,Contrabass,Tremolo Strings,Pizzicato Strings,Orchestral Harp,Timpani," +
  "String Ensemble 1,String Ensemble 2,Synth Strings 1,Synth Strings 2,Choir Aahs,Voice Oohs,Synth Voice,Orchestra Hit," +
  "Trumpet,Trombone,Tuba,Muted Trumpet,French Horn,Brass Section,Synth Brass 1,Synth Brass 2," +
  "Soprano Sax,Alto Sax,Tenor Sax,Baritone Sax,Oboe,English Horn,Bassoon,Clarinet," +
  "Piccolo,Flute,Recorder,Pan Flute,Blown Bottle,Shakuhachi,Whistle,Ocarina," +
  "Square Lead,Saw Lead,Calliope Lead,Chiff Lead,Charang Lead,Voice Lead,Fifths Lead,Bass + Lead," +
  "New Age Pad,Warm Pad,Polysynth Pad,Choir Pad,Bowed Pad,Metallic Pad,Halo Pad,Sweep Pad," +
  "Rain,Soundtrack,Crystal,Atmosphere,Brightness,Goblins,Echoes,Sci-Fi," +
  "Sitar,Banjo,Shamisen,Koto,Kalimba,Bagpipe,Fiddle,Shanai," +
  "Tinkle Bell,Agogo,Steel Drums,Woodblock,Taiko Drum,Melodic Tom,Synth Drum,Reverse Cymbal," +
  "Guitar Fret Noise,Breath Noise,Seashore,Bird Tweet,Telephone Ring,Helicopter,Applause,Gunshot").split(",");

// The notepat layout: each key is a semitone above the C of the current octave.
export const KEYS = [["z", -2], ["x", -1], ["c", 0], ["v", 1], ["d", 2], ["s", 3], ["e", 4], ["f", 5], ["w", 6], ["g", 7], ["r", 8], ["a", 9], ["q", 10], ["b", 11],
  ["h", 12], ["t", 13], ["i", 14], ["y", 15], ["j", 16], ["k", 17], ["u", 18], ["l", 19], ["o", 20], ["m", 21], ["p", 22], ["n", 23], [";", 24], ["'", 25]];
const SEMITONE = new Map(KEYS);
export const isSharp = semitone => [1, 3, 6, 8, 10].includes(((semitone % 12) + 12) % 12);

const file = () => join(configDir(), "voice.json");
export function loadVoice() {
  try {
    const saved = JSON.parse(readFileSync(file(), "utf8"));
    if (Number.isInteger(saved.program) && saved.program >= 0 && saved.program < 128) return { program: saved.program, name: PROGRAMS[saved.program] };
  } catch {}
  return null;
}
export function saveVoice(voice) {
  try { mkdirSync(dirname(file()), { recursive: true }); writeFileSync(file(), JSON.stringify(voice ? { program: voice.program } : {})); } catch {}
}

// The voice picker's rows: the two modes, then every voice under its family.
export function voiceItems() {
  const items = [
    { id: "off", label: "Typing ticks", detail: "the built-in key sound" },
    { id: "concert", label: "Concert mode", detail: "play, don't type" },
  ];
  FAMILIES.forEach((family, f) => {
    items.push({ id: "", label: family, detail: "", header: true });
    for (let p = f * 8; p < f * 8 + 8; p += 1) items.push({ id: `p${p}`, label: PROGRAMS[p], detail: String(p + 1), program: p });
  });
  return items;
}

export function midiVoice({ redraw = () => {} } = {}) {
  let child = null, unavailable = process.platform !== "win32", program = -1;
  const timers = new Map(), started = new Map();
  const held = new Set();
  const send = line => {
    if (unavailable) return false;
    if (!child) {
      const proc = spawn("python", ["-I", "-B", worker], { stdio: ["pipe", "ignore", "ignore"] });
      child = proc;
      const stopped = () => { if (child === proc) { child = null; unavailable = true; program = -1; } };
      proc.once("error", stopped); proc.once("exit", stopped); proc.stdin.on("error", stopped);
      program = -1;
    }
    if (child.stdin.writable && child.stdin.writableLength < 4096) { child.stdin.write(line + "\n"); return true; }
    return false;
  };
  const select = next => { if (next !== program && send(`prog 0 ${next}`)) program = next; };
  const stop = note => {
    clearTimeout(timers.get(note)); timers.delete(note); started.delete(note);
    if (held.delete(note)) { send(`off 0 ${note}`); redraw(); }
  };
  return {
    get available() { return !unavailable; },
    get held() { return held; },
    // `sustain` is how long the note rings after the press; a repeat of the
    // same key (a held key) extends it a little at a time, so a hold ends soon
    // after the finger lifts.
    note(voiceProgram, note, velocity = 96, sustain = 220) {
      if (unavailable || note < 0 || note > 127) return false;
      select(voiceProgram);
      const now = Date.now(), first = started.get(note);
      const repeat = first !== undefined && held.has(note);
      if (!repeat) { send(`on 0 ${note} ${velocity}`); started.set(note, now); held.add(note); redraw(); }
      clearTimeout(timers.get(note));
      // A press rings for `sustain`; a repeat only needs to outlast the next one.
      timers.set(note, setTimeout(() => stop(note), repeat ? 140 : sustain));
      timers.get(note).unref?.();
      return true;
    },
    // A voice heard once, as the picker moves over it.
    preview(voiceProgram, note = 64) {
      if (unavailable) return false;
      select(voiceProgram);
      stop(note);
      send(`on 0 ${note} 90`); held.add(note);
      clearTimeout(timers.get(note));
      timers.set(note, setTimeout(() => stop(note), 420));
      timers.get(note).unref?.();
      return true;
    },
    quiet() { for (const t of timers.values()) clearTimeout(t); timers.clear(); started.clear(); held.clear(); send("quiet"); redraw(); },
    close() {
      for (const t of timers.values()) clearTimeout(t);
      timers.clear(); started.clear(); held.clear();
      try { child?.stdin.end(); } catch {}
      child = null;
    },
  };
}

export function noteFor(key, octave) {
  const semitone = SEMITONE.get(key.toLowerCase());
  return semitone === undefined ? -1 : 12 * (octave + 1) + semitone;
}
export const noteName = midi => ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"][((midi % 12) + 12) % 12] + (Math.floor(midi / 12) - 1);
