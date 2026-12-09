// Sketch lib, 2026.10.30
// The pure half of Aesel sketch (also served at the legacy `/api/sketch`): what a generated drawing may contain, and
// how every drawing gets a tune. Kept apart from sketch.mjs so it can be
// tested without Mongo or a model.

// Generated code runs in visitors' browsers: drawing and a tune, no
// navigation, no mic, no links.
import { voiceMoods } from "../../public/aesthetic.computer/lib/voice-moods.mjs";

// Only this fixed tap action is added to a generated drawing. Model output
// itself still goes through the drawing-only validator.
export function glyphAction(word) {
  const match = /^(\w+) (letter|number) ([a-z0-9])$/.exec(word);
  if (!match || !Object.hasOwn(voiceMoods, match[1])) return "";
  const [, mood, kind, glyph] = match;
  if ((kind === "number") !== /^\d$/.test(glyph)) return "";
  return '\n(tap (speak "' + glyph.toUpperCase() + '" "' + mood + '" "' + kind + '"))';
}

export const DENY = new Set(("hop jump embed paste stamp painting steal putback source cache mic amplitude speaker " +
  "overtone tap delay debug log label bake die write say speak sing sample stample").split(" "));

// A tune is a `melody` (or `clock`) line. Both play on the synced AC clock:
// one plain note is one second of UTC, and the loop position is the absolute
// time modulo the loop, so every visitor hears the same note at the same
// moment, and `1s`/`2s...` visual cycles land on the beat.
const TUNE = /\((melody|clock)\s+([^()]+)\)/g;

export function tunes(source) {
  return [...source.matchAll(TUNE)].map((m) => m[2].trim()).filter(Boolean);
}

export const musical = (source) => tunes(source).length > 0;

// Inside a melody string, braces pick a voice and a volume. Only oscillators
// and physical voices: `{say}`, `{sample}`, `{#code}` and `"speech"` reach
// out of the drawing.
const VOICES = "sine|triangle|sawtooth|saw|square|harp|pluck|guitar|string|whistle|flute|ocarina|noise|noise-white";
const BRACE = new RegExp(`^\\{(?:(?:${VOICES})(?::[0-9.]+)?|[0-9.]+|-?[0-9.]+hz&?)\\}$`);

function safeTune(tune) {
  const quotes = (tune.match(/"/g) || []).length;
  if (quotes && !(quotes === 2 && /^"[^"]*"$/.test(tune))) return false;
  return (tune.match(/\{[^}]*\}/g) || []).every((b) => BRACE.test(b));
}

// It must also parse. Math glues to paren groups (`h/2+(sin f)*u`), but an
// operator with nothing on its left (` -(sin f)`) or standing between spaces
// (`w/2 - 5`) reads as a word of its own and draws wrong, and a CSS colour
// function blanks the whole frame. `lineFault` says what is wrong in words
// the model that wrote it can act on, or null when nothing is. It holds for
// one line or many, so the server checks each line as it streams in.
const near = (text, at) => text.slice(Math.max(0, at - 8), at + 12).replace(/\n/g, " ");
export function lineFault(text) {
  if (/https?:|:\/\/|\$[a-z0-9]/i.test(text)) return "it has a link or a $code in it";
  const bare = text.replace(/"[^"\n]*"/g, '""'); // a melody's signs are its own
  const lone = bare.match(/(?:^|\s)[-+*/%]\(/);
  if (lone) return `an operator before a paren has nothing on its left, as in \`${near(bare, lone.index)}\`, which reads as a word of its own; write (- 0 (sin frame)) instead`;
  const spaced = bare.match(/[^\s(]\s+[-+*/%]\s+[^\s)]/);
  if (spaced) return `an operator stands between spaces, as in \`${near(bare, spaced.index)}\`, which reads as a word of its own; write the math with no spaces, like h/2+u*0.1`;
  if (/\b(rgba?|hsla?)\(/i.test(text)) return "it uses rgb() or hsl(); colours are names or bare numbers";
  if (!tunes(text).every(safeTune)) return "its melody uses a voice or speech that is not allowed";
  const word = (text.match(/[a-z][a-z0-9_-]*/gi) || []).find((t) => DENY.has(t.toLowerCase()));
  return word ? `it uses \`${word}\`, which a drawing may not` : null;
}

export function fault(source) {
  if (source.length > 4000) return "it is over 4000 characters";
  const wrong = lineFault(source);
  if (wrong) return wrong;
  let depth = 0;
  for (const ch of source) {
    if (ch === "(") depth++;
    if (ch === ")" && --depth < 0) return "its parens do not balance";
  }
  return depth !== 0 ? "its parens do not balance" : null;
}
export const safe = (source) => !fault(source);

// The word as a tune: a..g are themselves, every other letter lands on the
// scale by its place in the alphabet, a space rests. `snake` → gbafe.
export function wordTune(word) {
  const notes = [...word.toLowerCase()].map((ch) => {
    if (ch === " ") return "_";
    if (ch >= "a" && ch <= "g") return ch;
    if (ch >= "h" && ch <= "z") return "cdefgab"[(ch.charCodeAt(0) - 97) % 7];
    return "";
  }).join("");
  const short = notes.replace(/_/g, "").length > 6 ? "." : "";
  return `{triangle:0.35} ${short}${notes}`;
}

// Every drawing sings: a model that forgot the tune gets the word's own, and
// loud voices come down to a volume that sits under a conversation.
const QUIET = 0.5;
export function tuned(word, program) {
  if (!program) return program;
  if (!musical(program)) return `${program.trim()}\n(melody "${wordTune(word)}")`;
  return program.replace(TUNE, (_, head, args) => {
    // Always quoted: a bare `{0.4}` is not a token KidLisp reads.
    let tune = args.trim().replace(/^"|"$/g, "").replace(/\{([a-z-]+:)?([0-9.]+)\}/g, (b, voice, vol) =>
      parseFloat(vol) > QUIET ? `{${voice || ""}${QUIET}}` : b);
    if (!/\{(?:[a-z-]+:)?[0-9.]+\}/.test(tune)) tune = `{0.4} ${tune}`;
    return `(${head} "${tune}")`;
  });
}

// One drawing per word at a time, owned by the server, not the request: the
// model keeps writing when the tab that asked closes, and a second visitor
// typing the same word mid-way joins the same drawing instead of starting
// another. `run(onText)` must settle to the result and never throw.
const inflight = new Map();
export function share(word, run) {
  if (inflight.has(word) || !run) return inflight.get(word) || null;
  const job = { text: "", listeners: new Set() };
  job.promise = run((t) => {
    job.text += t;
    for (const listen of job.listeners) try { listen(t); } catch {}
  }).finally(() => inflight.delete(word));
  inflight.set(word, job);
  return job;
}

// A job as a response body: what has been written so far, then every new
// piece, then `\n` + `end` + the JSON result. A reader that goes away is
// forgotten; the job is not.
export function streamFrom(job, end = "\u0000") {
  const encoder = new TextEncoder();
  let send = null;
  return new ReadableStream({
    start(controller) {
      send = (t) => { try { controller.enqueue(encoder.encode(t)); } catch {} };
      if (job.text) send(job.text);
      job.listeners.add(send);
      job.promise
        .then((result) => send(`\n${end}${JSON.stringify(result)}`), () => send(`\n${end}{"skip":true}`))
        .finally(() => { job.listeners.delete(send); try { controller.close(); } catch {} });
    },
    cancel() { if (send) job.listeners.delete(send); },
  });
}
