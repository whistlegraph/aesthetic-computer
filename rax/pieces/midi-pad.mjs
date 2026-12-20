// MIDI pad, 2026.12.20
// 🎹 The number pad at the edge of the courtyard Notepat: a piece on a small
// screen (panel.mjs). Its keys are a laptop's black caps. Type a General MIDI
// number, 1 to 128, as Notepat's own digit keys take it; `-` and `+` step to
// the voice before and after, and held they keep stepping.
//
// The host gives `midi`: { names, select, program(), pick(program), tick(n) }.
// `select` is Notepat's digit rule (lib/notepat-programs.mjs), `program()`
// the board's voice (0 to 127, or null when it plays a plain wave).
const KEY_W = 18, KEY_H = 13, LEFT = 3, TOP = 38;
const LABELS = ['1', '2', '3', '4', '5', '6', '7', '8', '9', '-', '0', '+'];
export const KEYS = LABELS.map((label, k) =>
  ({ label, x: LEFT + (k % 3) * 20, y: TOP + Math.floor(k / 3) * 14, w: KEY_W, h: KEY_H }));
export const keyAt = (x, y) => KEYS.find((k) => x >= k.x && x < k.x + k.w && y >= k.y && y < k.y + k.h) || null;

const BLACK = [14, 14, 16], CAP = [38, 38, 42], CAP_OVER = [56, 56, 62], CAP_EDGE = [66, 66, 72];
const LEGEND = [214, 214, 220], RED = [236, 50, 44], DIM = [120, 120, 128], TYPED = [255, 224, 102];
const TYPING_MS = 800, ASKED_MS = 1500;

// 🔌 The MIDI mark: a DIN socket seen from the front, its five pins on the lower arc and its key at the top.
function socket({ ink, plot, box }, cx, cy, r, colour) {
  ink(colour);
  for (let a = 0; a < 64; a++) {
    const t = (a / 64) * Math.PI * 2;
    plot(Math.round(cx + Math.cos(t) * r), Math.round(cy + Math.sin(t) * r));
  }
  box(cx - 1, cy - r, 3, 3);
  for (let p = 0; p < 5; p++) {
    const t = Math.PI * (p / 4), px = Math.round(cx + Math.cos(t) * (r - 4)), py = Math.round(cy + 1 + Math.sin(t) * (r - 4));
    box(px - 1, py - 1, 2, 2);
  }
}

export function midiPadPiece() {
  let over = null, buffer = '', typedAt = -Infinity, asked = null, askedAt = -Infinity;
  const presses = new Map();
  // The voice the pad shows: the one it asked for, until the board says its own.
  function shown(midi, now) {
    const real = midi.program();
    if (asked !== null && (real === asked || now - askedAt > ASKED_MS)) asked = null;
    return asked ?? real;
  }
  function pick(midi, program, now) {
    asked = program; askedAt = now;
    midi.pick(program);
  }
  function press(key, midi, now) {
    if (/\d/.test(key.label)) {
      const choice = midi.select(buffer, key.label, now, typedAt);
      buffer = choice.buffer; typedAt = now;
      midi.tick(Number(key.label));
      if (!choice.passthrough) pick(midi, choice.program, now); // (a lone 0 waits for the digit after it)
      return;
    }
    buffer = '';
    const from = shown(midi, now) ?? (key.label === '+' ? -1 : 0);
    pick(midi, (from + (key.label === '+' ? 1 : 127)) % 128, now);
    midi.tick(key.label === '+' ? 1 : 0);
  }
  return {
    boot() { over = null; presses.clear(); buffer = ''; asked = null; },
    paint({ wipe, ink, box, plot, write, text, screen, midi, paintCount }) {
      const now = performance.now(), typing = buffer && now - typedAt < TYPING_MS;
      const program = shown(midi, now);
      wipe(BLACK);
      ink(CAP).box(2, 2, screen.width - 4, 34);
      ink(CAP_EDGE).box(2, 2, screen.width - 4, 1);
      socket({ ink, plot, box }, 13, 13, 9, program === null && !typing ? DIM : LEGEND);
      const number = typing ? buffer : program === null ? '---' : String(program + 1).padStart(3, '0');
      ink(typing ? TYPED : program === null ? DIM : RED).write(number, { x: screen.width - 5 - text.width(number, 2), y: 6, size: 2 });
      // Its name under the number. A long one slides past, with a rest at each end.
      const name = program === null ? 'wave' : midi.names[program].toLowerCase();
      const room = screen.width - 8, wide = text.width(name), spare = Math.max(0, wide - room);
      const lap = spare + 60, at = paintCount % (lap * 2), slide = Math.max(0, Math.min(spare, (at < lap ? at : lap * 2 - at) - 30));
      ink(LEGEND).write(name, { x: 4 - slide, y: 26 });
      ink(BLACK).box(0, 24, 2, 12).box(screen.width - 2, 24, 2, 12);
      for (const k of KEYS) {
        const down = [...presses.values()].some((p) => p.key === k && p.over === k), sink = down ? 1 : 0;
        ink(down ? RED : k === over ? CAP_OVER : CAP).box(k.x, k.y + sink, k.w, k.h - 1);
        if (!down) ink(CAP_EDGE).box(k.x, k.y, k.w, 1);
        ink(down ? BLACK : LEGEND).write(k.label, { x: k.x + Math.floor((k.w - text.width(k.label)) / 2), y: k.y + 2 + sink });
      }
    },
    sim({ midi }, now = performance.now()) {
      for (const p of presses.values()) {
        if (!p.key || p.over !== p.key || /\d/.test(p.key.label) || now < p.repeatAt) continue;
        press(p.key, midi, now);
        p.repeatAt = now + 140;
      }
    },
    act({ event: e, midi }) {
      over = keyAt(e.x, e.y);
      const id = e.pointer ?? 1, p = presses.get(id), now = performance.now();
      if (e.is('touch')) {
        presses.set(id, { key: over, over, repeatAt: now + 400 });
        if (over) press(over, midi, now);
      } else if (p && e.is('draw')) p.over = over;
      else if (p && e.is('lift')) presses.delete(id);
    },
    leave() { presses.clear(); over = null; },
  };
}
