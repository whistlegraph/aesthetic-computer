// 🕰️ Wrist Prompt: the art behind AC's Apple Watch Photos face.
//
// It is the AC prompt with nothing typed: the prompt's own sky paper
// (lib/sky-paper.mjs + lib/sky-fx.mjs, keyed to the clock and weather over
// 90026), December Baby (lib/december-baby.mjs, the caret that flies as a
// rotorcraft) hovering low, and, leaving its mouth the way its captions do,
// a line of a real AC song (disks/song.mjs) spelled as the keys notepat
// plays it on (disks/notepat.mjs NOTE_TO_KEYBOARD_KEY), in notepat's
// colours (lib/note-colors.mjs), set in YWFT Processing. Type the letters
// into notepat and the line plays: the face is a route into it.
//
// The top of the screen is left as plain sky for the watch's one live time.
// No time, numbers, keys, buttons or wordmark are painted.
//
// Everything is a function of `scene` (time, weather, mood, song line,
// side, seed), so any moment can be painted again exactly the same. This
// module draws with AC's own pixel calls ($.ink/box/plot/line/paste) and
// hands back the vector layer (letters) and the glaze glow for the caller.

import { skyPaper, contrast, mix } from "../../../../system/public/aesthetic.computer/lib/sky-paper.mjs";
import { paintSky } from "../../../../system/public/aesthetic.computer/lib/sky-fx.mjs";
import { NOTE_COLOR_MAP_BASE, NOTE_COLOR_MAP_DAYGLO, NOTE_COLOR_MAP_MUTED } from "../../../../system/public/aesthetic.computer/lib/note-colors.mjs";

// 🌈 December Baby's ring colour (copied from lib/december-baby.mjs).
export const rainbow = (h) => {
  const a = (((h % 1) + 1) % 1) * 6, f = a - Math.floor(a), q = 1 - f;
  const [r, g, b] = [[1, f, 0], [q, 1, 0], [0, 1, f], [0, q, 1], [f, 0, 1], [1, 0, q]][Math.floor(a) % 6];
  return [Math.round(60 + 195 * r), Math.round(60 + 195 * g), Math.round(60 + 195 * b)];
};

const ease = (t) => t * t * (3 - 2 * t);
const lerp = (a, b, t) => a + (b - a) * t;

// 🚁 December Baby, drawn as lib/december-baby.mjs `drawFairy` draws it:
// motor arms, spinning rotor discs, skids, the glass block in its rainbow
// ring, and the KidLisp face baked at 8 × 6 and pasted at `u`.
// `now` stands in for performance.now(): it turns the blades and the ring.
export function drawFairy($, { x, y, w, h }, u, now, mood, flying, face, wings = 1) {
  const { ink } = $;
  const spin = now / (flying ? 55 : 85);
  for (const side of [-1, 1]) {
    const root = side < 0 ? x : x + w - u;
    const reach = Math.round(5 * u * wings);
    const hub = root + side * reach;
    const armY = y + 2 * u, rotorY = y - 2 * u;
    ink(70, 96, 114).box(Math.min(root, hub), armY, reach + u, 2 * u);
    ink(181, 214, 219).box(hub - u, rotorY + u, 3 * u, 3 * u);
    const blade = Math.round((2 + 2 * Math.abs(Math.cos(spin + side))) * u * wings);
    ink(35, 51, 68).box(hub - blade, rotorY + u, 2 * blade + u, u);
    ink(178, 244, 252).box(hub - blade, rotorY, 2 * blade + u, u);
    ink(...(side < 0 ? [255, 110, 132] : [120, 255, 181])).box(hub, rotorY, u, u);
    const leg = side < 0 ? x + u : x + w - 2 * u;
    ink(102, 136, 157).box(leg, y + h, u, 2 * u);
    ink(208, 223, 226).box(leg - u, y + h + 2 * u, 3 * u, u);
  }
  ink(18, 14, 36, 200).box(x, y, w, h);
  const ring = 2 * (w + h), seg = 4;
  const edge = (pos, len, draw) => {
    for (let k = 0; k < seg; k++) {
      const a = Math.round((len * k) / seg), b = Math.round((len * (k + 1)) / seg);
      ink(...rainbow((pos + a) / ring + now / 2400), 235);
      draw(a, b - a);
    }
  };
  edge(0, w, (a, l) => $.box(x + a, y, l, u));
  edge(w, h, (a, l) => $.box(x + w - u, y + a, u, l));
  edge(w + h, w, (a, l) => $.box(x + w - a - l, y + h - u, l, u));
  edge(2 * w + h, h, (a, l) => $.box(x, y + h - a - l, u, l));
  if (face && w >= 8 * u && h >= 6 * u && wings > 0.15)
    $.paste(face, Math.round(x + w / 2 - (8 * u) / 2), Math.round(y + h / 2 - (6 * u) / 2), u);
}

// 🎵 "C5" → { letter: "c", sharp: false, octave: 5, midi: 72 }.
const STEPS = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 };
export function parseNote(n) {
  const m = /^([A-Ga-g])([#b]?)(\d?)$/.exec(n);
  if (!m) return null;
  const letter = m[1].toLowerCase(), sharp = m[2] === "#", octave = m[3] ? +m[3] : 4;
  return { letter, sharp, octave, midi: 12 * (octave + 1) + STEPS[letter] + (sharp ? 1 : 0) };
}

// The key notepat plays a note on: "C5" → "+c" → "h", "F#" → "w".
// `keys` is notepat's own NOTE_TO_KEYBOARD_KEY.
export function noteKey(note, keys) {
  const shift = note.octave - 4;
  const sign = shift > 0 ? "+".repeat(shift) : "-".repeat(-shift);
  return keys?.[sign + note.letter + (note.sharp ? "#" : "")] ?? note.letter + (note.sharp ? "#" : "");
}

// notepat's colour for a note: base, dayglo an octave up, muted below. A
// sharp is a black key, its letter written light on the dark, so here it
// takes the paper's own ink.
function noteInk(note, paper) {
  if (note.sharp) return mix(paper.text, paper.background, 0.2);
  const map = note.octave > 4 ? NOTE_COLOR_MAP_DAYGLO : note.octave < 4 ? NOTE_COLOR_MAP_MUTED : NOTE_COLOR_MAP_BASE;
  return map[note.letter] || [255, 255, 255];
}

// A song's lines, as written in disks/song.mjs (one line per row of notes).
export function songLines(song) {
  const lines = [];
  let at = 0;
  // song.mjs flattens its notes with words(); the rows are its phrasing.
  // Rebuild them from the beats: a phrase ends on a note of 1.5 beats or more.
  const beats = song.beats || song.notes.map(() => 1);
  let line = [];
  for (const n of song.notes) {
    line.push({ name: n, beat: beats[at] ?? 1, syllable: song.lyrics?.[at] });
    if ((beats[at] ?? 1) >= 1.5 && line.length >= 4) { lines.push(line); line = []; }
    else if (line.length >= 9) { lines.push(line); line = []; }
    at++;
  }
  if (line.length) lines.push(line);
  return lines;
}

// The scene's layout in AC pixels: where the guide hovers and where its song goes.
export function compose(screen, scene) {
  const { width: W, height: H } = screen;
  const u = scene.u ?? 3;
  const w = 10 * u, h = 11 * u; // shapeOf(prompt): 13∶15 at ten-by-eleven units
  const side = scene.side ?? 1; // +1: the song leaves to the right
  const cx = Math.round(W / 2 - side * W * (scene.offset ?? 0.17));
  const cy = Math.round(H * (scene.height ?? 0.7));
  return { u, w, h, x: Math.round(cx - w / 2), y: Math.round(cy - h / 2), side };
}

// 🖌️ Paint the AC-pixel layer. Returns what the caller lays over it at
// display resolution: the glaze glow and the sung letters.
export function paint($, scene, { faces, keys }) {
  const { screen } = $;
  const now = scene.time; // ms since epoch: the sky's moment
  const paper = skyPaper(scene.weather ?? null, scene.dark ?? true, now, scene.zone);
  paintSky($, paper, scene.drift ?? 0);

  const pose = compose(screen, scene);
  const mood = scene.mood ?? "happy";
  drawFairy($, pose, pose.u, scene.spin ?? now, mood, false, faces[mood]);

  // 💡 The glow December Baby sends the glaze: [x, y, radius, hue] in uv,
  // its radius grown with the guide (28 AC pixels at u = 2).
  const cx = pose.x + pose.w / 2, cy = pose.y + pose.h / 2;
  const glow = [cx / screen.width, cy / screen.height, (14 * pose.u) / screen.height,
    (scene.moods[mood].angel ? 1 : 0) + scene.moods[mood].hue];

  // 🎶 The song line is the guide's caption: as in december-baby `spell`,
  // each letter flies from the mouth to its place, settling on an ease-out
  // with a little hop. Places run left to right, spaced by beats and raised
  // by pitch, so the settled row is the melody's contour. A still frame shows them
  // landed; `scene.flying` holds any still in the air.
  const u = pose.u;
  const notes = scene.line.map((n) => ({ ...n, note: parseNote(n.name) })).filter((n) => n.note);
  const midis = notes.map((n) => n.note.midi);
  const low = Math.min(...midis), range = Math.max(1, Math.max(...midis) - low);
  const steps = notes.map((n) => Math.max(0.8, Math.min(2, n.beat)));
  const beats = steps.reduce((a, b) => a + b, 0);
  const unit = Math.min(12, (screen.width * 0.74) / beats); // AC pixels a beat
  const rowW = beats * unit;
  const rowX = Math.max(10, Math.min(screen.width - 10 - rowW,
    Math.round(screen.width / 2 - rowW / 2 + pose.side * screen.width * 0.06)));
  const rise = Math.min(1.3, 24 / range); // AC pixels a semitone
  const baseY = pose.y - 2 * u - 13; // the lowest note sits just over the rotors
  const mouth = { x: cx, y: pose.y + pose.h / 2 + 2 * u };
  const flying = scene.flying ?? []; // travel of the newest notes still in the air (newest last)
  const letters = [];
  let at = 0;
  notes.forEach((n, i) => {
    const slot = { x: rowX + (at + steps[i] / 2) * unit, y: baseY - (n.note.midi - low) * rise };
    at += steps[i];
    const late = notes.length - 1 - i; // 0: the newest
    const travel = late < flying.length ? flying[flying.length - 1 - late] : 1;
    const settle = 1 - (1 - travel) ** 2;
    const x = lerp(mouth.x, slot.x, settle);
    const y = lerp(mouth.y - 4, slot.y, settle) - 3 * u * Math.sin(Math.PI * travel);
    let color = noteInk(n.note, paper);
    const behind = mix(paper.top, paper.bottom, y / screen.height);
    for (let k = 0; k < 12 && contrast(color, behind) < 3.2; k++) color = mix(color, [255, 255, 255], 0.12);
    letters.push({ text: noteKey(n.note, keys), x, y, color, travel, note: n.name, syllable: n.syllable });
  });
  return { paper, pose, glow, letters, mouth };
}
