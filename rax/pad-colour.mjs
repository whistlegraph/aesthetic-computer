// 🎨 A pad's own colour (2026-12-06, @jeffrey: "if xbox controllers report their
// color or we can deduce color or pattern from serial number … can we make that
// apparent"). They do not: an Xbox pad says its maker and model to a browser
// (045e:0b13) and nothing of its shell, over Bluetooth or the wire, and no list
// ties a serial to a colour (a DualSense does say, in its factory serial; that
// is not read here either). So the player says it once: `pad blue` at the
// prompt, or `raxPadColour('shock blue')` in the console, and the small pad in
// the top bar and its P1 / P2 wear it, so two pads of one model are told apart.
//
// What it is kept by: a browser gives two pads of one model the same name, and
// tells them apart only by `index`, the order they were first pressed in since
// the page's browser started. So a colour is kept by model and index
// ("045e:0b13#0"): right for as long as the pads keep their order, and swapped
// if they are woken in the other order after a restart. Where the machine can
// say which pad is which (`window.raxPadKeys[index]`), that is the key instead.
//
// 🎮 The FF1 says (2026-12-06, @jeffrey: "yeah go ahead"): its pad bridge
// (bin/ff1-volume.py /pads) gives each pad an `id`, eight hex digits of a salted
// hash of its Bluetooth address — the address itself never reaches the page or
// localStorage. client.mjs pollPads ties a row to a browser index by the buttons
// held, `padNames` turns that into raxPadKeys, and the colour is kept as
// "pad:1a2b3c4d": the blue pad is blue whichever is woken first. A colour chosen
// before this, under the index, goes once to the pad first seen there (`adoptPadColour`).
import { padSaid } from './pad-art.mjs';

// The colours Xbox pads are sold in, by their names, and plain words for them.
export const PAD_COLOURS = {
  'carbon black': 0x2b2c31, 'robot white': 0xe9e9ee, 'shock blue': 0x1f6fe0, 'pulse red': 0xd9262c, 'electric volt': 0xd7f03c,
  'deep pink': 0xf04a9a, 'velocity green': 0x3fae49, 'astral purple': 0x7a5cc4, 'sky cipher': 0x5fb8e8, 'gold shadow': 0xb9975b,
  black: 0x2b2c31, white: 0xe9e9ee, blue: 0x1f6fe0, red: 0xd9262c, volt: 0xd7f03c, yellow: 0xf2c230, pink: 0xf04a9a,
  green: 0x3fae49, purple: 0x7a5cc4, orange: 0xf08a3c, grey: 0x8d8f99, gray: 0x8d8f99, gold: 0xb9975b, teal: 0x2bb4cc,
};
const STORE = 'rax:pad-colours';

// A colour from what was typed: one of the names, or #rrggbb. → a number, or null.
export function colourOf(said = '') {
  const s = String(said).trim().toLowerCase().replace(/\s+/g, ' ');
  if (Object.hasOwn(PAD_COLOURS, s)) return PAD_COLOURS[s];
  const hex = /^#?([0-9a-f]{6})$/.exec(s);
  return hex ? parseInt(hex[1], 16) : null;
}

// What a pad's colour is kept by: the machine's own name for it where there is one, else its model and the browser's index.
export function padKey({ id = '', index = 0 } = {}, named = null) {
  if (named) return 'pad:' + named;
  const { vendor, product, name } = padSaid(id);
  return (vendor ? vendor + ':' + product : name.toLowerCase() || 'pad') + '#' + (Number.isInteger(index) ? index : 0);
}

const storage = () => { try { return globalThis.localStorage || null; } catch { return null; } };
const machineName = (index) => { try { return (globalThis.top?.raxPadKeys || globalThis.raxPadKeys)?.[index] || null; } catch { return globalThis.raxPadKeys?.[index] || null; } };
let kept = null, readAt = -Infinity;
// (Read again at most twice a second: another view of a split screen may have set one. All the views share one list.)
function all(store = storage(), now = globalThis.performance?.now?.() ?? 0) {
  if (kept && now - readAt < 500) return kept;
  readAt = now;
  try { const v = JSON.parse(store?.getItem(STORE) || '{}'); kept = v && typeof v === 'object' ? v : {}; } catch { kept = {}; }
  return kept;
}

// The colour chosen for a pad { id, index }: a number, or null when none was.
export function padColour(pad, store = storage()) {
  if (!pad?.id) return null;
  const v = all(store)[padKey(pad, machineName(pad.index))];
  return Number.isInteger(v) ? v : null;
}
// Choose it (`said`: a name or #rrggbb; 'off' or nothing forgets it). → the colour, or null.
export function setPadColour(pad, said, store = storage()) {
  const colour = colourOf(said), key = padKey(pad, machineName(pad?.index));
  readAt = -Infinity;
  const list = { ...all(store) };
  if (colour === null) delete list[key]; else list[key] = colour;
  kept = list;
  try { store?.setItem(STORE, JSON.stringify(list)); } catch {}
  return colour;
}

// What the bridge calls each bound pad: `bindings` is browser index → the row's `key` (a Linux input name, new at every reconnect), `rows` what /pads said. → { index: id }, only for an id of the bridge's own shape.
export function padNames(bindings, rows = []) {
  const names = {};
  for (const [index, key] of bindings) {
    const id = rows.find((row) => row.key === key)?.id;
    if (typeof id === 'string' && /^[0-9a-f]{8}$/.test(id)) names[index] = id;
  }
  return names;
}
// A pad just named by the machine takes the colour that was kept under its index, where it has none of its own; the index gives it up, so the other pad never takes it too. → whether one moved.
export function adoptPadColour(pad, named, store = storage()) {
  if (!pad?.id || !named) return false;
  readAt = -Infinity;
  const list = { ...all(store) }, old = padKey(pad), key = padKey(pad, named);
  if (!Number.isInteger(list[old]) || key in list) return false;
  list[key] = list[old];
  delete list[old];
  kept = list;
  try { store?.setItem(STORE, JSON.stringify(list)); } catch {}
  return true;
}

const light = (c) => (.299 * (c >> 16 & 255) + .587 * (c >> 8 & 255) + .114 * (c & 255)) / 255;
// A pad's drawing (pad-art.mjs `padArt`) in a chosen shell: the body takes the colour, the d-pad and sticks stand off it, the face buttons keep their own.
export function tintArt(art, colour) {
  if (!Number.isInteger(colour)) return art;
  const pale = light(colour) > .55, detail = pale ? 0x3a3b44 : 0xb9bcc8;
  const lit = (k) => art.ink[k] === 0xffffff ? 0xffffff : detail; // (a button held stays lit)
  return { rows: art.rows, ink: { ...art.ink, o: colour, '+': lit('+'), s: lit('s'), h: pale ? 0x26272e : 0xe9e9ee } };
}
// The colour as ink for a mark or a word on the dark bar: a dark shell is lifted so it can be read.
export function markInk(colour, or = null) {
  if (!Number.isInteger(colour)) return or;
  if (light(colour) >= .4) return colour;
  const up = (v) => Math.round(v + (255 - v) * .5);
  return (up(colour >> 16 & 255) << 16) | (up(colour >> 8 & 255) << 8) | up(colour & 255);
}

// `pad blue`, `pad shock blue`, `pad #1f6fe0`, `pad off`: what the prompt takes. → { said } to set, or null when the line is not this.
export function padCommand(line = '') {
  const m = /^pad(?: colou?r)? (.+)$/i.exec(String(line).trim());
  if (!m) return null;
  const said = m[1].trim().toLowerCase();
  return said === 'off' || said === 'none' || colourOf(said) !== null ? { said } : null;
}

// (The console's way, and a test's: `raxPadColour('pulse red')` for the first pad, `raxPadColour('robot white', 1)` for the second.)
try {
  if (globalThis.window) window.raxPadColour = (said, index = 0) => {
    const pad = Array.from(navigator.getGamepads?.() || []).find(p => p?.index === index);
    return pad ? setPadColour(pad, said) : null;
  };
} catch {}
