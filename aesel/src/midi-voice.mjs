// The typing voice and concert mode: General MIDI through midi-synth.cs, then
// midi-out.ps1, then midi-out.py, each where the one before will not start.
// A terminal reports key presses and no releases, so a note sounds for a short
// while after the press, and a held key (its auto-repeat) keeps it going.
import { spawn } from "node:child_process";
import { fileURLToPath } from "node:url";
import { createHash } from "node:crypto";
import { readFileSync, writeFileSync, mkdirSync, existsSync, renameSync, readdirSync, rmSync } from "node:fs";
import { dirname, join } from "node:path";
import { configDir, cacheDir } from "./paths.mjs";

const beside = name => fileURLToPath(new URL(`./${name}`, import.meta.url));
const WINDOWS = process.env.SystemRoot || "C:\\Windows";
// Aesel's own synth answers in about 20 ms, the WinRT synth in about 35, and
// winmm's wavetable synth in over 200. winmm stays for a device named in
// AESEL_MIDI_DEVICE, and as the last fallback.
const NATIVE = ["midi-synth"];
const WINRT = [join(WINDOWS, "System32", "WindowsPowerShell", "v1.0", "powershell.exe"),
  "-NoLogo", "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", beside("midi-out.ps1")];
const WINMM = ["python", "-I", "-B", beside("midi-out.py")];

// Aesel's synth is built once per version of midi-synth.cs, with the C#
// compiler every Windows has. `done` gets the program's path, or null.
function nativeSynth(done) {
  let told = false;
  const tell = exe => { if (!told) { told = true; done(exe); } };
  try {
    const source = beside("midi-synth.cs"), dir = cacheDir();
    const name = `midi-synth-${createHash("sha256").update(readFileSync(source)).digest("hex").slice(0, 12)}`;
    const exe = join(dir, `${name}.exe`);
    if (existsSync(refusal(exe))) return tell(null);
    if (existsSync(exe)) return tell(exe);
    const csc = ["Framework64", "Framework"].map(bits => join(WINDOWS, "Microsoft.NET", bits, "v4.0.30319", "csc.exe")).find(existsSync);
    if (!csc) return tell(null);
    mkdirSync(dir, { recursive: true });
    const partial = join(dir, `${name}.${process.pid}.exe`);
    const build = spawn(csc, ["-nologo", "-optimize+", "-debug-", `-out:${partial}`, source], { stdio: "ignore", windowsHide: true });
    build.once("error", () => tell(null));
    build.once("exit", code => {
      try { if (code === 0) renameSync(partial, exe); } catch {}
      // A build that did not land goes, and what earlier versions left.
      try {
        rmSync(partial, { force: true });
        for (const old of readdirSync(dir)) if (old.startsWith("midi-synth-") && !old.startsWith(`${name}.`)) rmSync(join(dir, old), { force: true });
      } catch {}
      tell(existsSync(exe) ? exe : null);
    });
  } catch { tell(null); }
}
// Windows may refuse to run a program built here; Smart App Control does. It
// is asked once: a refused build is removed and marked, and not made again.
const refusal = exe => exe.replace(/\.exe$/, ".refused");
function refused(command) {
  if (!/midi-synth-\w+\.exe$/.test(command)) return;
  try { writeFileSync(refusal(command), ""); rmSync(command, { force: true }); } catch {}
}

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
  const workers = process.env.AESEL_MIDI_DEVICE ? [WINMM] : [NATIVE, WINRT, WINMM];
  let child = null, ready = false, unavailable = process.platform !== "win32", program = -1, wanted = null;
  let building = false, closes = 0;
  const timers = new Map(), started = new Map();
  const held = new Set();
  // A worker prints one line once its synth is open. Nothing is sent before
  // that, so keys pressed while it starts are not played late in a clump.
  const start = () => {
    if (unavailable || child || building) return;
    if (workers[0] === NATIVE) {
      building = true;
      const closed = closes;
      nativeSynth(exe => {
        building = false;
        if (exe) workers[0] = [exe]; else workers.shift();
        if (closed === closes) start();
      });
      return;
    }
    const [command, ...args] = workers[0];
    // A worker that stops hands over to the next; the last one leaves no voice.
    const next = () => { if (workers.length > 1) { workers.shift(); start(); } else unavailable = true; };
    let proc;
    try { proc = spawn(command, args, { stdio: ["pipe", "pipe", "ignore"], windowsHide: true }); }
    catch { refused(command); next(); return; }
    child = proc; ready = false; program = -1;
    const stopped = () => {
      if (child !== proc) return;
      child = null; ready = false; program = -1;
      next();
    };
    proc.once("error", () => { refused(command); stopped(); });
    proc.once("exit", stopped); proc.stdin.on("error", stopped);
    proc.stdout.once("data", () => {
      if (child !== proc) return;
      ready = true;
      if (wanted) { const [voiceProgram, note] = wanted; wanted = null; voice.preview(voiceProgram, note); }
    });
  };
  const send = line => {
    if (!child || !ready) return false;
    if (child.stdin.writable && child.stdin.writableLength < 4096) { child.stdin.write(line + "\n"); return true; }
    return false;
  };
  const select = next => { if (next !== program && send(`prog 0 ${next}`)) program = next; };
  const stop = note => {
    clearTimeout(timers.get(note)); timers.delete(note); started.delete(note);
    if (held.delete(note)) { send(`off 0 ${note}`); redraw(); }
  };
  const voice = {
    get available() { return !unavailable; },
    get held() { return held; },
    // Opens the synth ahead of the first note; that takes about half a second.
    warm() { start(); },
    // `sustain` is how long the note rings after the press; a repeat of the
    // same key (a held key) extends it a little at a time, so a hold ends soon
    // after the finger lifts.
    note(voiceProgram, note, velocity = 96, sustain = 220) {
      if (unavailable || note < 0 || note > 127) return false;
      start();
      if (!ready) return false;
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
      start();
      // One asked for while the synth opens is heard when it is ready.
      if (!ready) { wanted = [voiceProgram, note]; return true; }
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
      const proc = child;
      child = null; ready = false; wanted = null; closes += 1;
      try { proc?.stdin.end(); } catch {}
    },
  };
  return voice;
}

export function noteFor(key, octave) {
  const semitone = SEMITONE.get(key.toLowerCase());
  return semitone === undefined ? -1 : 12 * (octave + 1) + semitone;
}
export const noteName = midi => ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"][((midi % 12) + 12) % 12] + (Math.floor(midi / 12) - 1);
