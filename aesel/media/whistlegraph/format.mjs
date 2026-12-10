// format.mjs — the .whistlegraph file: a drawing you sing, as data.
//
// A whistlegraph is a drawing whose strokes are its score. Each stroke (a
// mark) is drawn while a syllable is sung, so the picture is how the song is
// remembered. The file keeps the drawing and the singing apart, which is what
// lets one drawing be sung in several languages and voices, drawn a little
// differently each time, and played back by any renderer:
//
//   { format: "ac.whistlegraph", version: 1,
//     manifest: { code, title, author, renderer, description },
//     marks:  [{ name, note, notes, points: [[x, y], …], alts: [[[x, y], …], …] }],
//     voices: [{ id, lang, singer, audio, start,
//                syllables: [{ text, mark, from, to }, …] }],
//     files:  { "song.mp3": { type, base64 } } }
//
// marks     The drawing, in no language. Points are in any units; a player
//           fits the drawing's bounds to its screen. `note` is a MIDI number.
//           `alts` are other ways to draw the same mark: other takes.
// turns     The whistlegraph rule: a turn of 30° or more inside a mark ends
//           one gesture and starts the next. A mark sung on several
//           syllables shifts to the next syllable at a turn; any other turn
//           is a bend inside its syllable. `notes` (optional) gives each
//           gesture's MIDI note in order; without it a turn steps along
//           the major pentatonic (C D E G A), up when the pen heads up the
//           page and down when it heads down. A smooth curve holds its note.
// voices    One singer in one language. Each syllable names the mark it draws
//           (`mark`, an index) or null for a pickup, where the pen travels and
//           draws nothing. Seconds count from `start` in the voice's audio.
//           Two syllables may share a mark: the stroke runs across both. Every
//           mark is sung at least once in every voice.
// audio     A key of `files`, or an https address. No local paths.
// files     Embedded media, base64.
//
// The same type is served as application/vnd.aesthetic.whistlegraph+json,
// after .oskie. Nothing in this file runs code, and it imports nothing, so
// the AC runtime can load it in a browser as Aesel loads it in node.
export const FORMAT = "ac.whistlegraph";
export const VERSION = 1;
export const MIME = "application/vnd.aesthetic.whistlegraph+json";
export const EXTENSION = "whistlegraph";

export const LIMITS = Object.freeze({ marks: 512, points: 4096, allPoints: 131072, alts: 16, voices: 16, syllables: 1024, seconds: 600, text: 40, files: 8 });
export const TURN_DEGREES = 30; // the whistlegraph rule: a turn this sharp starts a new gesture, a shift or a bend
export const SCALE = Object.freeze([0, 2, 4, 7, 9]); // where a turn steps when the mark writes no notes: the major pentatonic

/** The note a turn bends to from `note`: the next step of SCALE up (rise 1) or down (rise -1); across (0) holds it. */
export function bend(note, rise) {
  if (!rise) return note;
  let n = note;
  do n += rise; while (n > 0 && n < 127 && !SCALE.includes(((n % 12) + 12) % 12));
  return n;
}

const LANG = /^[a-z]{2,3}(-[A-Za-z0-9]{2,8})*$/;
const AUDIO_TYPES = /^audio\/(mpeg|mp4|wav|x-wav|ogg|flac|aac|webm)$/;
const isPath = (points) => Array.isArray(points) && points.length >= 2 && points.every((p) => Array.isArray(p) && p.length === 2 && Number.isFinite(p[0]) && Number.isFinite(p[1]));

/** Everything wrong with a whistlegraph, as sentences a person or a model can act on. Empty when it is sound. */
export function whistlegraphProblems(raw) {
  const problems = [];
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return ["A whistlegraph is a JSON object."];
  if (raw.format !== FORMAT) problems.push(`format must be "${FORMAT}".`);
  if (raw.version !== VERSION) problems.push(`version must be ${VERSION}.`);
  if (raw.manifest !== undefined && (typeof raw.manifest !== "object" || Array.isArray(raw.manifest))) problems.push("manifest must be an object.");
  const marks = Array.isArray(raw.marks) ? raw.marks : null;
  if (!marks?.length) problems.push("marks is empty: a whistlegraph draws at least one mark.");
  else if (marks.length > LIMITS.marks) problems.push(`At most ${LIMITS.marks} marks.`);
  let total = 0;
  (marks || []).slice(0, LIMITS.marks).forEach((mark, i) => {
    const where = `marks[${i}]${mark?.name ? ` (${mark.name})` : ""}`;
    if (!isPath(mark?.points)) { problems.push(`${where}: points must be at least two [x, y] pairs.`); return; }
    if (mark.points.length > LIMITS.points) problems.push(`${where}: at most ${LIMITS.points} points.`);
    total += mark.points.length;
    if (mark.note !== undefined && !(Number.isInteger(mark.note) && mark.note >= 0 && mark.note <= 127)) problems.push(`${where}: note is a MIDI number, 0–127.`);
    if (mark.notes !== undefined && !(Array.isArray(mark.notes) && mark.notes.length >= 1 && mark.notes.length <= 64 && mark.notes.every((n) => Number.isInteger(n) && n >= 0 && n <= 127))) problems.push(`${where}: notes is a list of MIDI numbers, one for each gesture.`);
    if (mark.alts !== undefined) {
      if (!Array.isArray(mark.alts) || mark.alts.length > LIMITS.alts) problems.push(`${where}: alts is a list of at most ${LIMITS.alts} other paths.`);
      else mark.alts.forEach((alt, k) => { if (!isPath(alt)) problems.push(`${where}: alts[${k}] must be at least two [x, y] pairs.`); else total += alt.length; });
    }
  });
  if (total > LIMITS.allPoints) problems.push(`${total} points in all; at most ${LIMITS.allPoints}.`);
  const files = raw.files ?? {};
  if (typeof files !== "object" || Array.isArray(files)) problems.push("files must be an object of name → { type, base64 }.");
  else {
    const names = Object.keys(files);
    if (names.length > LIMITS.files) problems.push(`At most ${LIMITS.files} files.`);
    for (const name of names) {
      if (!/^[\w][\w.-]{0,63}$/.test(name)) problems.push(`files: "${name}" is not a plain file name.`);
      if (typeof files[name]?.type !== "string" || typeof files[name]?.base64 !== "string") problems.push(`files["${name}"] needs a type and base64 bytes.`);
    }
  }
  const voices = Array.isArray(raw.voices) ? raw.voices : null;
  if (!voices?.length) problems.push("voices is empty: a whistlegraph is sung by at least one voice.");
  else if (voices.length > LIMITS.voices) problems.push(`At most ${LIMITS.voices} voices.`);
  (voices || []).slice(0, LIMITS.voices).forEach((voice, v) => {
    const where = `voices[${v}]${voice?.id ? ` (${voice.id})` : ""}`;
    if (typeof voice?.id !== "string" || !voice.id) problems.push(`${where}: give it an id.`);
    if (typeof voice?.lang !== "string" || !LANG.test(voice.lang)) problems.push(`${where}: lang is a language tag such as en, da or es-MX.`);
    if (voice?.audio !== undefined) {
      const audio = String(voice.audio);
      if (/^https:\/\//.test(audio)) { /* fetched by the player */ }
      else if (!Object.hasOwn(files || {}, audio)) problems.push(`${where}: audio "${audio}" is neither a key of files nor an https address.`);
      else if (!AUDIO_TYPES.test(files[audio]?.type || "")) problems.push(`${where}: files["${audio}"] is not an audio type.`);
    }
    if (voice?.start !== undefined && !(Number(voice.start) >= 0)) problems.push(`${where}: start is seconds into the audio, 0 or more.`);
    const syllables = Array.isArray(voice?.syllables) ? voice.syllables : null;
    if (!syllables?.length) { problems.push(`${where}: syllables is empty.`); return; }
    if (syllables.length > LIMITS.syllables) problems.push(`${where}: at most ${LIMITS.syllables} syllables.`);
    const sung = new Set();
    syllables.slice(0, LIMITS.syllables).forEach((syllable, s) => {
      const at = `${where} syllables[${s}]${syllable?.text ? ` (${syllable.text})` : ""}`;
      if (typeof syllable?.text !== "string" || syllable.text.length > LIMITS.text) problems.push(`${at}: text is a string of at most ${LIMITS.text} characters.`);
      const from = Number(syllable?.from), to = Number(syllable?.to);
      if (!(from >= 0) || !(to > from) || to > LIMITS.seconds) problems.push(`${at}: needs 0 ≤ from < to ≤ ${LIMITS.seconds} seconds.`);
      if (syllable?.mark !== null && syllable?.mark !== undefined) {
        if (!Number.isInteger(syllable.mark) || syllable.mark < 0 || syllable.mark >= (marks?.length || 0)) problems.push(`${at}: mark ${syllable.mark} is not a mark's index (use null for a pickup).`);
        else sung.add(syllable.mark);
      }
    });
    const unsung = (marks || []).map((_, i) => i).filter((i) => !sung.has(i));
    if (marks?.length && unsung.length) problems.push(`${where}: never sings mark${unsung.length > 1 ? "s" : ""} ${unsung.join(", ")}; every voice draws the whole picture.`);
  });
  return problems;
}

/** A whistlegraph from bytes, text or an object, with defaults filled. Throws with every problem at once. */
export function readWhistlegraph(source) {
  let raw = source;
  if (source instanceof Uint8Array) raw = new TextDecoder().decode(source);
  if (typeof raw === "string") {
    try { raw = JSON.parse(raw); } catch (error) { throw new Error(`Not a whistlegraph: ${error.message}`); }
  }
  const problems = whistlegraphProblems(raw);
  if (problems.length) throw new Error(problems.join("\n"));
  const manifest = raw.manifest || {};
  return {
    format: FORMAT,
    version: VERSION,
    manifest: { title: String(manifest.title || manifest.code || "whistlegraph"), ...manifest },
    marks: raw.marks.map((mark) => ({ ...mark, alts: mark.alts || [] })),
    voices: raw.voices.map((voice) => ({ ...voice, start: Number(voice.start) || 0, syllables: voice.syllables.map((s) => ({ text: s.text, mark: s.mark ?? null, from: Number(s.from), to: Number(s.to) })) })),
    files: raw.files || {},
  };
}

/** The file as text: one mark or syllable a line, so a diff reads. */
export function writeWhistlegraph(wg) {
  const line = (value) => JSON.stringify(value);
  const marks = wg.marks.map((mark) => {
    const { alts, ...rest } = mark;
    return `    ${line(alts?.length ? { ...rest, alts } : rest)}`;
  });
  const voices = wg.voices.map((voice) => {
    const { syllables, ...rest } = voice;
    return `    ${line(rest).slice(0, -1)}, "syllables": [\n${syllables.map((s) => `      ${line(s)}`).join(",\n")}\n    ]}`;
  });
  const files = Object.keys(wg.files || {}).length ? `,\n  "files": ${line(wg.files)}` : "";
  return `{\n  "format": ${line(FORMAT)},\n  "version": ${VERSION},\n  "manifest": ${line(wg.manifest || {})},\n  "marks": [\n${marks.join(",\n")}\n  ],\n  "voices": [\n${voices.join(",\n")}\n  ]${files}\n}\n`;
}

// ── a performance: one voice, one take ───────────────────────────────

// A small seeded generator (mulberry32), so a take is the same every time it is asked for.
function random(seed) {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

/** The voice a player asked for: an index, an id, or a language. The first voice otherwise. */
export function voiceIndex(wg, wanted) {
  if (Number.isInteger(wanted) && wanted >= 0 && wanted < wg.voices.length) return wanted;
  const found = wg.voices.findIndex((voice) => voice.id === wanted || voice.lang === wanted);
  return found < 0 ? 0 : found;
}

// Take 0 is the drawing as written. Any other take chooses, mark by mark,
// among the written path and its alternates, the same way for the same take.
function choosePaths(wg, take) {
  if (!take) return wg.marks.map((mark) => mark.points);
  const next = random(take * 2654435761);
  return wg.marks.map((mark) => { const options = [mark.points, ...mark.alts]; return options[Math.floor(next() * options.length)]; });
}

/** How far apart turns are measured: 3% of the drawing's size, so hand jitter does not count. */
export function turnStep(wg) { const box = bounds(wg); return 0.03 * Math.hypot(box.w, box.h); }

/**
 * Where a path turns by TURN_DEGREES or more, as fractions of its length.
 * Readings of one corner on neighbouring steps count once. `rise` is where
 * the pen heads next: 1 up the page, -1 down, 0 across.
 */
export function turnsOf(points, step) {
  const path = resample(points, step), turns = [];
  for (let k = 1; k + 1 < path.length; k++) {
    const a = Math.atan2(path[k][1] - path[k - 1][1], path[k][0] - path[k - 1][0]);
    const b = Math.atan2(path[k + 1][1] - path[k][1], path[k + 1][0] - path[k][0]);
    const degrees = Math.abs(((b - a + 3 * Math.PI) % (2 * Math.PI)) - Math.PI) * (180 / Math.PI);
    if (degrees < TURN_DEGREES) continue;
    const ahead = path[Math.min(path.length - 1, k + 2)], dx = ahead[0] - path[k][0], dy = ahead[1] - path[k][1];
    const rise = Math.abs(dy) < 0.35 * Math.hypot(dx, dy) ? 0 : dy < 0 ? 1 : -1;
    const turn = { at: k / (path.length - 1), degrees: Math.round(degrees), rise, k };
    const last = turns[turns.length - 1];
    if (last && k - last.k <= 2) { if (turn.degrees > last.degrees) turns[turns.length - 1] = turn; }
    else turns.push(turn);
  }
  return turns.map(({ k, ...turn }) => ({ ...turn, at: +turn.at.toFixed(3) }));
}

/**
 * A mark's gestures as one voice sings it: the path cut at its turns, each
 * piece with its syllable, seconds and note. The mark's syllables take the
 * turns nearest where each one starts as their shifts; other turns are bends,
 * and a syllable's time is shared among its gestures by length.
 */
function gesturesOf(mark, points, sung, step) {
  const turns = turnsOf(points, step), from = sung[0].from, to = sung[sung.length - 1].to, whole = to - from || 1;
  const shifts = new Set();
  let after = -1;
  for (let j = 1; j < sung.length; j++) {
    const want = (sung[j].from - from) / whole;
    let best = -1;
    for (let t = after + 1; t < turns.length - (sung.length - 1 - j); t++) if (best < 0 || Math.abs(turns[t].at - want) < Math.abs(turns[best].at - want)) best = t;
    if (best < 0) break;
    shifts.add(best); after = best;
  }
  const cuts = [0, ...turns.map((t) => t.at), 1];
  const pieces = cuts.slice(1).map((at1, g) => ({ at0: cuts[g], at1, turn: g ? turns[g - 1] : null, kind: g === 0 ? "start" : shifts.has(g - 1) ? "shift" : "bend" }));
  let s = 0;
  for (const piece of pieces) { if (piece.kind === "shift") s++; piece.s = s; }
  const last = pieces[pieces.length - 1].s;
  let note = mark.notes?.[0] ?? mark.note;
  return pieces.map((piece, g) => {
    const own = pieces.filter((p) => p.s === piece.s), length = own.reduce((sum, p) => sum + (p.at1 - p.at0), 0) || 1;
    const a = sung[piece.s].from, b = piece.s === last ? to : sung[piece.s].to, before = own.slice(0, own.indexOf(piece)).reduce((sum, p) => sum + (p.at1 - p.at0), 0);
    if (g) note = mark.notes?.[g] ?? (note === undefined ? undefined : bend(note, piece.turn.rise));
    return { kind: piece.kind, at0: piece.at0, at1: piece.at1, syllable: sung[piece.s].index, from: +(a + ((b - a) * before) / length).toFixed(3), to: +(a + ((b - a) * (before + piece.at1 - piece.at0)) / length).toFixed(3), note, ...(piece.turn ? { degrees: piece.turn.degrees, rise: piece.turn.rise } : {}) };
  });
}

/**
 * What a player draws: each mark with the seconds it is drawn in, in the
 * order it is sung, its gestures, and the syllables to show. Marks sung
 * across several syllables run from the first one's start to the last one's end.
 */
export function perform(wg, { voice = 0, take = 0 } = {}) {
  const v = voiceIndex(wg, voice), sung = wg.voices[v];
  const paths = choosePaths(wg, take | 0), step = turnStep(wg);
  const byMark = new Map();
  sung.syllables.forEach((syllable, index) => {
    if (syllable.mark === null) return;
    byMark.set(syllable.mark, [...(byMark.get(syllable.mark) || []), { ...syllable, index }]);
  });
  const strokes = [...byMark].map(([mark, list]) => {
    list.sort((a, b) => a.from - b.from);
    const from = list[0].from, to = Math.max(...list.map((s) => s.to));
    return { mark, name: wg.marks[mark].name, note: wg.marks[mark].notes?.[0] ?? wg.marks[mark].note, from, to, points: paths[mark], gestures: gesturesOf(wg.marks[mark], paths[mark], list, step) };
  }).sort((a, b) => a.from - b.from);
  const end = Math.max(...sung.syllables.map((s) => s.to));
  return { voice: v, id: sung.id, lang: sung.lang, take: take | 0, strokes, syllables: sung.syllables, seconds: end };
}

/** The bounds of every path in the file, alternates included, so a drawing does not move between takes. */
export function bounds(wg) {
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  for (const mark of wg.marks) for (const path of [mark.points, ...(mark.alts || [])]) for (const [x, y] of path) {
    if (x < x0) x0 = x; if (y < y0) y0 = y; if (x > x1) x1 = x; if (y > y1) y1 = y;
  }
  return { x0, y0, x1, y1, w: x1 - x0 || 1, h: y1 - y0 || 1 };
}

/** Even steps along a polyline, `step` apart, ends kept. */
export function resample(points, step) {
  const out = [points[0]];
  let carry = 0;
  for (let i = 1; i < points.length; i++) {
    const [ax, ay] = points[i - 1], [bx, by] = points[i];
    const length = Math.hypot(bx - ax, by - ay);
    let at = step - carry;
    while (at <= length) { out.push([ax + ((bx - ax) * at) / length, ay + ((by - ay) * at) / length]); at += step; }
    carry = length - (at - step);
  }
  const last = points[points.length - 1], tail = out[out.length - 1];
  if (Math.hypot(last[0] - tail[0], last[1] - tail[1]) > step * 0.25) out.push(last);
  return out;
}

/**
 * What a person would look at. Turns of 30° or more are the drawing's
 * gestures, listed, not faults. Advice only where the drawing and the singing
 * disagree: a mark sung on more syllables than its turns can part, a notes
 * list that does not match the gestures, and syllables that run into each other.
 */
export function checkWhistlegraph(wg) {
  const step = turnStep(wg), notes = [], gestures = [];
  const named = (i) => `marks[${i}]${wg.marks[i].name ? ` (${wg.marks[i].name})` : ""}`;
  wg.marks.forEach((mark, i) => {
    [mark.points, ...mark.alts].forEach((points, alt) => {
      const turns = turnsOf(points, step);
      if (turns.length) gestures.push({ mark: i, ...(alt ? { alt: alt - 1 } : {}), turns: turns.map(({ at, degrees }) => ({ at, degrees })) });
      if (!alt && mark.notes && mark.notes.length !== turns.length + 1) notes.push(`${named(i)} has ${turns.length + 1} gesture${turns.length ? "s" : ""} (a turn of ${TURN_DEGREES}° or more starts one) but ${mark.notes.length} notes.`);
    });
  });
  wg.voices.forEach((voice) => {
    const count = new Map();
    for (const syllable of voice.syllables) if (syllable.mark !== null) count.set(syllable.mark, (count.get(syllable.mark) || 0) + 1);
    for (const [i, n] of count) {
      const turns = turnsOf(wg.marks[i].points, step).length;
      if (n > 1 && turns < n - 1) notes.push(`${voice.id}: ${named(i)} is sung on ${n} syllables but turns ${turns} time${turns === 1 ? "" : "s"}; draw a turn of ${TURN_DEGREES}° or more where each new syllable starts.`);
    }
    voice.syllables.forEach((syllable, s) => {
      const next = voice.syllables[s + 1];
      if (next && next.from < syllable.from) notes.push(`${voice.id}: "${next.text}" starts before "${syllable.text}".`);
      else if (next && next.from < syllable.to - 0.02) notes.push(`${voice.id}: "${syllable.text}" runs ${(syllable.to - next.from).toFixed(2)} s into "${next.text}".`);
    });
  });
  return { notes, gestures, marks: wg.marks.length, voices: wg.voices.map((voice) => `${voice.id} (${voice.lang})`), seconds: Math.max(...wg.voices.flatMap((voice) => voice.syllables.map((s) => s.to))) };
}
