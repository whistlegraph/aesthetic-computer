// Toon voice: speech without recorded words.
//
// A character says a line as a run of short notes, one for each syllable, in
// AC's own instruments: a whistle, a howl with the syllable's vowel in it, or
// a chirp. The words go up in a bubble; the notes carry who is talking and
// how they mean it. A question climbs, a full stop falls, a shout jumps.
//
//   say("Can it fly?", { f: 40, voice: { kind: "whistle", pitch: 880 } })
//     → { len, cues: [{ f, kind, params }], poses: "M0A6A8…" }
//
// `poses` is two characters a frame, a mouth shape and how open it is 0–9,
// which is what the player moves a speaker's mouth by. It imports nothing.

const lift = { i: 7, y: 5, e: 4, a: 0, o: -3, u: -5 };
const shapes = { a: "A", e: "E", i: "E", y: "E", o: "O", u: "O" };

/** The syllables of a line: [{ text, vowel, gap }], gap being frames of rest before it. */
export function syllables(text) {
  const out = [];
  let gap = 0;
  for (const token of text.match(/[A-Za-z']+|[.,!?…-]+|\s+/g) || []) {
    if (/^\s+$/.test(token)) { gap += 1; continue; }
    if (/^[.,!?…-]+$/.test(token)) { gap += /[,…-]/.test(token) ? 4 : 6; continue; }
    const word = token.toLowerCase().replace(/'/g, "");
    const chunks = word.match(/[^aeiouy]*[aeiouy]+(?:[^aeiouy]+(?![aeiouy]))?/g) || [word];
    // A silent final e does not get a note of its own.
    if (chunks.length > 1 && /^[^aeiouy]+e$/.test(chunks[chunks.length - 1])) chunks.splice(-2, 2, chunks[chunks.length - 2] + chunks[chunks.length - 1]);
    chunks.forEach((chunk, i) => {
      const vowels = chunk.match(/[aeiouy]+/)?.[0] || "a";
      out.push({ text: chunk, vowel: vowels[0], long: vowels.length > 1, first: i === 0, loud: token === token.toUpperCase() && token.length > 1, gap: i ? 0 : gap });
    });
    gap = 0;
  }
  return out;
}

/**
 * Turn a line into notes and mouth shapes starting at frame `f`.
 *   voice.kind    "whistle" (default), "howl" or "chirp"
 *   voice.pitch   the speaker's home note in Hz
 *   voice.pace    frames a syllable (default 4)
 *   voice.range   how far the melody strays, 1 = as written
 */
export function say(text, { f = 0, fps = 24, voice = {} } = {}) {
  const { kind = "whistle", pitch = 880, pace = 4, range = 1, volume = 0.3, pan = 0, rasp = 0.1, scale = 1 } = voice;
  const list = syllables(text), ask = /\?\s*$/.test(text), shout = /!\s*$/.test(text);
  const cues = [];
  let poses = "", at = 0;
  list.forEach((s, i) => {
    const place = list.length > 1 ? i / (list.length - 1) : 1, last = list.length - 1 - i;
    let step = lift[s.vowel] ?? 0;
    step += ask ? (last < 2 ? 7 - 3 * last : -1) : shout ? (s.first ? 3 : 0) + (last === 0 ? 4 : 0) : 2 - 5 * place;
    const tone = pitch * 2 ** (step * range / 12);
    const next = list[i + 1], glide = next ? pitch * 2 ** (((lift[next.vowel] ?? 0) - (lift[s.vowel] ?? 0)) * 0.25 * range / 12) : (ask ? 1.12 : 0.9);
    const frames = pace + (s.long ? 1 : 0) + (last === 0 ? 2 : 0);
    poses += "M0".repeat(s.gap);
    at += s.gap;
    const seconds = frames / fps, loud = volume * (s.loud || shout ? 1.25 : 1);
    if (kind === "howl") cues.push({ f: f + at, kind: "howl", params: {
      pitch: tone, slide: tone * (next ? 0.96 : glide), vowel: "aeiou".includes(s.vowel) ? s.vowel : "i", scale, rasp,
      vibrato: 0.15, attack: 0.012, release: 0.05, duration: seconds * 0.92, volume: loud, pan } });
    else if (kind === "chirp") cues.push({ f: f + at, kind: "chirp", params: {
      pitch: tone * 2, slide: tone * 2 * (next ? 1.2 : glide), count: 1, volume: loud * 0.7, pan } });
    else cues.push({ f: f + at, kind: "synth", params: {
      type: "whistle", tone, slide: tone * (next ? 1 + (glide / pitch - 1) : glide), duration: seconds * 0.95,
      attack: 0.12, decay: 0.55, volume: loud, pan } });
    const shape = /^[fv]/.test(s.text) ? "F" : shapes[s.vowel] || "A", closed = /^[mbp]/.test(s.text);
    for (let k = 0; k < frames; k++) {
      const open = closed && k === 0 ? 0 : Math.round(9 * Math.sin(Math.PI * (k + 0.6) / (frames + 0.4)) * (s.loud || shout ? 1 : 0.8));
      poses += (open ? (k === 0 && shape === "A" ? "E" : shape) : "M") + Math.max(0, Math.min(9, open));
    }
    at += frames;
  });
  return { len: at, cues, poses };
}
