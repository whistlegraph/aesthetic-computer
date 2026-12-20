// 📡 No signal (2026-12-06, @jeffrey, of a television that said "offline" over an empty room: "i dont even see why we should load the world while offline / or like we could probably be cooler"). With no server answering and no picture held, rax draws no world: its mark coming apart on a dark screen, the words "no signal" and one honest line under them, until the room's first picture cuts in. Three parts, none of which touch the page: when the screen shows (signalStep), how long until the server is asked again (retryIn), and the screen itself as rectangles (noSignalFrame), which every renderer draws alike as HUD geometry (view.mjs).
import { raxMark } from './rax-mark.mjs';
import { THEME } from './highlight.mjs';

// Delay the offline screen on initial connection, then fade it out on recovery.
export const SIGNAL = { grace: 1200, cut: 420, stuck: 10000 };

// The rule, one frame to the next. `wanted`: the page is looking for a room (its sheet open, not left on purpose, not between two rooms). `open`: the socket is. `pictured`: there is a picture of the room to draw (its first snapshot, or the last one held through an outage: that has the shutdown's own breakdown, client.mjs `stale`).
// → { since, shown, cutAt }: when the wait began, whether the screen is up, and when it last gave way to a picture.
// A socket that has closed, or a browser that says it is offline, is no signal at once; one still opening has the grace. Once up the screen stays up through the socket's opening, to the first picture: no empty room between.
export function signalStep(was, { now, wanted, open, closed = false, pictured, online = true }) {
  if (!wanted) return { since: null, shown: false, cutAt: null };
  if (pictured) return { since: null, shown: false, cutAt: was?.shown ? now : was?.cutAt ?? null };
  const shownBefore = !!was?.shown;
  if (open && !shownBefore) return { since: null, shown: false, cutAt: null };
  const since = was?.since ?? now;
  return { since, shown: shownBefore || closed || !online || now - since >= SIGNAL.grace, cutAt: null };
}
// How far through the cut, 0 to 1, or null when there is none.
export const signalCut = (state, now) => state?.cutAt != null && now - state.cutAt < SIGNAL.cut ? Math.max(0, (now - state.cutAt) / SIGNAL.cut) : null;

// ⏳ How long until the server's health is asked again, after `tries` askings that got no answer. The first ten seconds are as they were (a second, then every two: a restart is back inside them, and the room is rejoined as it answers); after that it doubles to eight and stays there. Each is a quarter longer or shorter by chance, so a room of pages does not ask in step.
export function retryIn(tries, random = Math.random, restarting = false) {
  const n = Math.max(0, Math.floor(tries) || 0);
  // During an announced process change, the first immediate request
  // often lands just before the replacement starts listening.
  const base = restarting && n >= 1 && n <= 3 ? 180 * 2 ** (n - 1)
    : n === 0 ? 1000 : n < 5 ? 2000 : Math.min(8000, 2000 * 2 ** (n - 4));
  const r = Number(random());
  return Math.min(8000, Math.round(base * (0.75 + 0.5 * (Number.isFinite(r) ? Math.min(1, Math.max(0, r)) : 0.5))));
}

// The line under the words: what is being looked for, how many times, for how long.
export function signalLine({ tries = 0, seconds = 0, online = true } = {}) {
  if (!online) return 'offline, waiting for a network'; // (commas: the HUD's small face has no middle dot)
  const s = Math.max(0, Math.floor(seconds) || 0);
  return `searching for nearest Aesthetic.Computer server...${tries > 1 ? `, try ${tries}` : ''}${s >= 3 ? `, ${s < 100 ? s + ' s' : Math.floor(s / 60) + ' min'}` : ''}`;
}

// One reading for the held room and the first connection. Only the
// visual version counts down, so a screen reader hears changes once.
export function reconnectNotice(links) {
  return links && `Reconnecting. Internet ${links.internet}. AC ${links.ac}.`;
}

export function reconnectLines(links, cols = 48, update = false) {
  const title = update ? 'reconnecting after update'
    : links?.seconds > 0 ? `reconnecting in ${links.seconds}s` : 'reconnecting';
  const lines = [{ text:title.length < cols ? title : 'reconnecting', color:THEME.text }];
  if (!links) return lines;
  const reading = (name, state, ms) => {
    const label = name + ' ' + state;
    const timed = Number.isFinite(ms) ? label + ' ' + ms + ' ms' : label;
    const color = state === 'online' ? THEME.string
      : state === 'checking' || state === 'waiting' ? THEME.verb : 0xff857e;
    return { text:timed.length < cols ? timed : label, color };
  };
  lines.push(reading('internet', links.internet), reading('AC', links.ac, links.ms));
  return lines;
}

export const GROUND = 0x06080e; // (the dark a wrist's face drops a row to: wrist.mjs wristSkizz)
const BAR = 0x0c1019, BAR_EDGE = 0x1c2334, BAND = 0x10141f, RED = 0x5a1020, BLUE = 0x102a6a, AXES = { x: 0xe5322d, y: 0x2fbf3a, z: 0x3a5bff };
const X_LEFT = 16, X_RIGHT = 22, X_MID = 5; // (where the mark's X stands in it, in its own pixels: rax-mark.mjs)
const MARK = (() => {
  const m = raxMark({ glitch: 0, shadow: false }), cols = [];
  for (const p of m.pixels) (cols[p.x] ||= []).push({ y: p.y, color: parseInt(p.color.slice(1), 16) });
  return { w: m.w, h: m.h, cols };
})();
const hash = (frame, n, m = 0) => { let h = (Math.imul(n | 0, 374761393) + Math.imul(m | 0, 668265263) + Math.imul(frame | 0, 2246822519)) | 0; h = Math.imul(h ^ (h >>> 13), 1274126177); return ((h ^ (h >>> 16)) >>> 0) / 4294967296; };
const dimmed = (c, k) => (((c >> 16 & 255) * k) << 16) | (((c >> 8 & 255) * k) << 8) | ((c & 255) * k);

// 🖼️ The screen, W by H of the HUD's pixels, `unit` of them to a HUD pixel, from the top left with y down. → { rects, words, key }: `rects` is five numbers a rectangle (x, y, w, h, colour), later ones over earlier; `words` are { text, x, y, unit, color, small }, x their middle and y their top; `key` changes when the picture does (thirty times a second; four, `mild`).
// The mark stands whole most of the time, a column now and then falling out of it and growing back, its X's three axes running out to the edges in dashes that walk outward (looking); a few times a second for a moment it storms: rows tear sideways in bands, red and blue pull off it, rows drop to dark. A bar rolls slowly down and torn bands of static cross the whole of it. All of it is runs and dashes: static a pixel at a time is too slow for a television's main thread (the wrist's face found that).
// During recovery a single dark layer fades off the first live picture.
const ease = x => x*x*(3-2*x);
export const signalOpacity = cut => 1 - ease(Math.max(0, Math.min(1, cut)));

// Keep the room visible through short dropouts and let the last distortion
// settle over the first live frames. Audio and wrist timing stay independent.
export function signalStrength() {
  let level = 0, restored = null;
  return (loss, now, reduced) => {
    if (reduced) { level = 0; restored = null; return 0; }
    if (loss > 0) {
      restored = null;
      level = .2 * ease(loss);
    } else if (level) {
      restored ??= now;
      const remaining = signalOpacity((now - restored) / SIGNAL.cut);
      if (!remaining) level = 0;
      return level * remaining;
    }
    return level;
  };
}
export function noSignalFrame({ W, H, unit = 1, now, since = now, mild = false, cut = null, line = '', reconnect = null }) {
  const u = Math.max(1, unit), frame = Math.floor(now / (mild ? 250 : 33)), t = Math.max(0, now - since) / 1000;
  const rects = [], words = [];
  const rect = (x, y, w, h, c) => { if (w > 0 && h > 0) rects.push(Math.round(x), Math.round(y), Math.round(w), Math.round(h), c); };
  const cell = Math.max(u, Math.floor(Math.min(W * 0.55 / MARK.w, H * 0.30 / MARK.h) / u) * u);
  const mw = MARK.w * cell, mh = MARK.h * cell, mx = Math.round((W - mw) / 2 / u) * u, my = Math.round((H * 0.36 - mh / 2) / u) * u;
  if (cut !== null) {
    if (!mild && cut < 1) rect(0, 0, W, H, GROUND);
    return { rects, words, key: 'fade:' + W + ':' + H + ':' + rects.length };
  }
  if (!mild) {
    const barH = Math.round(H * 0.16), by = ((now / 7000) % 1) * (H + barH) - barH;
    rect(0, by, W, barH, BAR); rect(0, by + barH - u, W, u, BAR_EDGE);
    for (let b = 0; b < 3; b++) { // (torn bands: where they are changes six times a second)
      const f = Math.floor(frame / 5) + b * 17;
      if (hash(f, b, 11) < 0.55) rect(0, Math.floor(hash(f, b, 12) * H / u) * u, W, (1 + Math.floor(hash(f, b, 13) * 5)) * u, BAND);
    }
  }
  // The mark. A column falls out of it (a second in six or so, each at its own time) and is back after; a band of rows tears aside; a row drops to dark.
  const storm = !mild && hash(Math.floor(now / 420), 1, 21) < 0.28;
  const burst = mild || !storm ? 0 : 1 + Math.floor(hash(Math.floor(frame / 3), 2, 22) * 2);
  const hop = !mild && storm && hash(Math.floor(frame / 3), 3, 23) < 0.15 ? (Math.floor(hash(frame, 4, 24) * 3) - 1) * cell : 0;
  const tearOf = (row) => {
    if (mild) return 0;
    const f = Math.floor(frame / 3), band = Math.floor(row / 2), p = storm ? 0.45 : 0.03;
    return hash(f, band, 31) < p ? Math.round((hash(f, band, 32) - 0.5) * (storm ? 6 : 2)) * cell : 0;
  };
  const dark = (row) => !mild && hash(Math.floor(frame / 3), row, 33) < (storm ? 0.15 : 0.02);
  {
    // The axes, out of the X: x and z along its two strokes, y level through its middle, each a row of squares, every other one lit, the lit ones walking outward and dimmer as they go.
    const step = mild ? 0 : Math.floor(now / 240), side = Math.max(u, Math.round(cell / 2 / u) * u), at = (cx, cy) => [mx + cx * cell + hop, my + cy * cell + hop];
    const ray = ([x, y], dx, dy, color) => {
      for (let k = 1; k < 90; k++) {
        const px = x + dx * k * cell + (dx < 0 ? -side : 0), py = y + dy * k * cell + (dy < 0 ? -side : 0);
        if (px > W || px < -side || py > H || py < -side) break;
        if (((k - step) % 2 + 2) % 2 === 0) rect(px, py, side, side, dimmed(color, Math.max(0.18, 0.75 - k * 0.03)));
      }
    };
    ray(at(X_LEFT, 0), -1, -1, AXES.x); ray(at(X_RIGHT, MARK.h), 1, 1, AXES.x);
    ray(at(X_RIGHT, 0), 1, -1, AXES.z); ray(at(X_LEFT, MARK.h), -1, 1, AXES.z);
    ray([mx + X_RIGHT * cell + hop, my + X_MID * cell + hop + Math.round((cell - side) / 2)], 1, 0, AXES.y);
  }
  for (let pass = 0; pass < 3; pass++) {
    if (pass < 2 && !burst) continue;
    for (let cx = 0; cx < MARK.cols.length; cx++) {
      const pixels = MARK.cols[cx];
      if (!pixels) continue;
      const period = 8 + 10 * hash(0, cx, 41), fall = mild ? -1 : ((t / period + hash(0, cx, 42)) % 1) * period; // (seconds into this column's turn: it falls for the first of them, is gone a moment, and is back)
      const dropped = fall >= 0 && fall < 1.1 ? Math.floor(fall * fall * 26) * cell : 0;
      if (fall >= 1.1 && fall < 1.5) continue;
      for (const p of pixels) {
        if (dark(p.y)) continue;
        const x = mx + cx * cell + tearOf(p.y) + (pass === 0 ? -burst * cell : pass === 1 ? burst * cell : 0), y = my + p.y * cell + hop + dropped;
        if (y >= H) continue;
        rect(x, y, cell, cell, pass === 0 ? RED : pass === 1 ? BLUE : dropped ? dimmed(p.color, Math.max(0.3, 1 - fall * 0.7)) : p.color);
      }
    }
  }
  // Static: dashes, a HUD pixel high. More of them inside the bar.
  const dashes = Math.round(Math.min(150, Math.max(24, (W * H) / (u * u) / 1800)) * (mild ? 0.3 : 1));
  for (let n = 0; n < dashes; n++) {
    const x = Math.floor(hash(frame, n, 51) * W / u) * u, y = Math.floor(hash(frame, n, 52) * H / u) * u, long = (1 + Math.floor(hash(frame, n, 53) * 7)) * u;
    const v = mild ? 0x30 : 0x28 + Math.floor(hash(frame, n, 54) * 0x90), tinted = !mild && hash(frame, n, 55) < 0.06;
    rect(x, y, long, u, tinted ? [0xe5322d, 0x2fbf3a, 0x3a5bff][n % 3] : (v << 16) | (v << 8) | Math.min(255, v + 12));
  }
  {
    const big = Math.min(3 * u, W / 58, H / 80);
    let y = my + mh + cell;
    const row = (tokens, size) => {
      const length = tokens.reduce((sum, [text]) => sum + text.length, 0);
      const scale = Math.min(size, W * 0.92 / (6 * length));
      let left = (W - (6 * length - 1) * scale) / 2;
      for (const [text, color] of tokens) {
        words.push({ text, x: left + (6 * text.length - 1) * scale / 2, y, unit: scale, color, small: false });
        left += 6 * text.length * scale;
      }
      y += 10 * scale;
    };
    row([['no signal', THEME.key]], big);
    const size = Math.min(2 * u, H / 125);
    if (reconnect) {
      for (const {text, color} of reconnectLines(reconnect)) row([[text, color]], size);
    } else if (line.startsWith('searching for nearest ')) {
      const stats = line.split(', ').slice(1);
      const pulse = mild || Math.floor(now / 650) % 2 === 0;
      row([['searching', THEME.verb], [' for nearest', THEME.key]], size);
      row([['Aesthetic', THEME.head], ['.', 0xff69b4], ['Computer', THEME.string], [' server', THEME.head],
        ['...', stats.length || pulse ? THEME.verb : THEME.dim]], size);
      if (stats.length) {
        const tokens = stats.join('  ').split(/(\d+)/).filter(Boolean).map(text => [text, /^\d/.test(text) ? THEME.number : THEME.key]);
        row([...tokens, [' _', pulse ? THEME.verb : THEME.dim]], size);
      }
    } else if (line) {
      row(line.split(', ').map((text, i) => [i ? ', ' + text : text, i ? THEME.head : THEME.verb]), size);
    }
  }
  const status = reconnect ? JSON.stringify(reconnect) : line;
  return { rects, words, key: `${frame}:${W}:${H}:${u}:${status}` };
}
