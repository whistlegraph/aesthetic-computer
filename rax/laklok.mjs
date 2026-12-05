// 🔔 Laklok in rax: the Laer Klokken chat ("learn the clock": the `laklok`
// piece, laklok.com) as a place, the top of a clock tower. It is a partition
// (partitions.mjs): a cube of the lattice that is a room of its own, `4,0,0`,
// the first cube of the neighbourhood east of the origin's, reached by its
// numbers (`rax.ac/~4,0,0`) or its words (`rax.ac/~laklok`, `~laer-klokken`,
// `~klokken`). Bodies arrive on the tower's top, in the belfry: the deck is
// the room's block (16 m square, the tower under it as under any room made
// by name), four pillars at its corners carry the clock's housing over it,
// with a face on each side telling Copenhagen's time, and a spire over that.
// A bell hangs in the middle. Whoever goes over the rail falls and is stood
// on the top again. On the deck's north side are two screens:
//
//   the window  the real `laklok` page (ac-window.mjs), stepped in to and
//               used as it is at its own address. Whoever writes there
//               writes as the handle that page is signed in as, through AC's
//               own chat server, which alone says who may write and what.
//   the board   the room's last lines, read from AC's public endpoint
//               (`/api/chat-messages?instance=clock`), for everyone: a guest,
//               a page on rax.ac where the window is a still card, a drone.
//               It cannot be written on.
//
// 🔒 What is kept apart. rax never writes to Laklok and holds no token of it:
// the board asks without credentials, and the window is the viewer's own page
// and session (told to nobody: ac-window.mjs). rax's own room chat (`say`) is
// a different thing and stays one: lines to the bodies in the room, never
// stored, never sent to Laklok; and nothing of Laklok is sent through rax's
// socket. Only what AC already shows anyone is shown here: a deleted line is
// left out, and no address, account or presence of a reader is read.
//
// This file is the room's words, measurements and sums, for the server and
// the page alike. The board's drawing is pieces/laklok-board.mjs.

import { partition } from './partitions.mjs';

const PART = partition('laklok');
export const LAKLOK = PART.key; // the room's key is its cube's: `c0x4y0z0`
export const LAKLOK_CUBE = PART.cube, LAKLOK_WORDS = PART.words, LAKLOK_ADDRESS = PART.address;

// 🪟 The window and 📋 the board: the middle of each face in the room's
// metres (the deck is 16 m square; yaw 0 faces south, as a kiosk's does).
// They stand side by side, 5 m north of the middle, under the housing.
export const LAKLOK_WINDOW = Object.freeze({ id: 'ac-laklok', piece: 'laklok', rooms: [LAKLOK], x: 1.3, y: 1.9, z: 5, yaw: 0, w: 4.8, h: 3, cols: 320, rows: 200 });
export const LAKLOK_BOARD = Object.freeze({ id: 'laklok-board', x: -2.9, y: 1.9, z: 5, yaw: 0, w: 2.4, h: 3, cols: 192, rows: 240, deep: 0.08 });

// 🧍 Bodies arrive on the tower's top, in rows south of the bell, facing the screens: the first in the middle, the next to either side of it.
export const laklokSpawn = (seat) => ({ x: (seat % 2 ? 1 : -1) * (0.55 + Math.floor((seat % 8) / 2) * 1.1), z: -2.2 - Math.floor(seat / 8) * 1.2, yaw: 0 });

// 🏛️ The belfry, in the room's metres (the deck's top is y 0). Pillars at
// the corners, a rail between them, the housing over them, the spire's
// steps over that. The pillars, the rail and the housing are solid.
export const BELFRY = Object.freeze({
  half: 8, // the deck: the room's block
  pillar: { at: 7.3, wide: 1, tall: 7 },
  rail: { at: 7.65, thick: 0.3, tall: 0.8 },
  housing: { half: 8, y0: 7, y1: 12 },
  spire: [[7, 1.3], [5.6, 1.3], [4.2, 1.4], [2.8, 1.5], [1.5, 1.7], [0.6, 2]], // [half-width, height] of each step up
  mast: 2.4,
  bell: { y: 5.5, wide: 1.5, tall: 1.5 },
});
// 🕰️ The clocks: a face on each side of the housing, turned outward, and a
// small one inside over the window. Each is a world panel (panel.mjs) with
// pieces/laklok-clock.mjs on it.
const H = BELFRY.housing, FACE = { w: 4.4, h: 4.4, cols: 88, rows: 88, deep: 0.1 }, FACE_Y = (H.y0 + H.y1) / 2, OUT = H.half + 0.06;
export const LAKLOK_CLOCKS = Object.freeze([
  { id: 'laklok-clock-south', x: 0, y: FACE_Y, z: -OUT, yaw: 0, ...FACE },
  { id: 'laklok-clock-west', x: -OUT, y: FACE_Y, z: 0, yaw: 90, ...FACE },
  { id: 'laklok-clock-north', x: 0, y: FACE_Y, z: OUT, yaw: 180, ...FACE },
  { id: 'laklok-clock-east', x: OUT, y: FACE_Y, z: 0, yaw: 270, ...FACE },
  { id: 'laklok-clock-inside', x: 1.3, y: 4.7, z: 5, yaw: 0, w: 1.8, h: 1.8, cols: 72, rows: 72, deep: 0.08 },
].map(Object.freeze));

// 🧱 What a body meets on the deck, besides the deck (world.mjs roofBoxes):
// the same list on the server and on every page.
const solid = (xMin, xMax, yMin, yMax, zMin, zMax, belfry) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, belfry });
let boxes = null;
export function laklokBoxes() {
  if (boxes) return boxes;
  const { pillar: P, rail: R, housing: G } = BELFRY, list = [];
  for (const sx of [-1, 1]) for (const sz of [-1, 1])
    list.push(solid(sx * P.at - P.wide / 2, sx * P.at + P.wide / 2, 0, P.tall, sz * P.at - P.wide / 2, sz * P.at + P.wide / 2, 'pillar'));
  const run = P.at - P.wide / 2; // a rail runs from pillar to pillar
  for (const s of [-1, 1]) {
    list.push(solid(-run, run, 0, R.tall, s * R.at - R.thick / 2, s * R.at + R.thick / 2, 'rail'));
    list.push(solid(s * R.at - R.thick / 2, s * R.at + R.thick / 2, 0, R.tall, -run, run, 'rail'));
  }
  list.push(solid(-G.half, G.half, G.y0, G.y1, -G.half, G.half, 'housing'));
  return (boxes = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The belfry as it is drawn (view.mjs, over the room's own roof and
// tower): `box(cx, cy, cz, w, h, d, sides, darker sides, top)`.
const STONE = 0xb9ae98, STONE_DARK = 0x8f8572, STONE_LIT = 0xd6ccb6, COPPER = 0x4f9a86, COPPER_DARK = 0x3a7566, COPPER_LIT = 0x6fbfa8, BRONZE = 0xb8862b, BRONZE_DARK = 0x7d5a1a, TIMBER = 0x4a3526;
export function paintLaklok({ box }) {
  const { pillar: P, rail: R, housing: G, spire, mast, bell: B } = BELFRY;
  const stand = (b, color, dark, top = color) => box((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2, b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, color, dark, top);
  for (const b of laklokBoxes()) {
    if (b.belfry === 'pillar') {
      stand(b, STONE, STONE_DARK, STONE_LIT);
      // (a foot and a head to each pillar)
      const cx = (b.xMin + b.xMax) / 2, cz = (b.zMin + b.zMax) / 2;
      box(cx, 0.2, cz, P.wide + 0.3, 0.4, P.wide + 0.3, STONE_LIT, STONE, STONE_LIT);
      box(cx, P.tall - 0.25, cz, P.wide + 0.3, 0.5, P.wide + 0.3, STONE_LIT, STONE, STONE_LIT);
    } else if (b.belfry === 'rail') {
      // (a rail is a coping on balusters: the solid is the whole of it)
      const along = b.xMax - b.xMin > b.zMax - b.zMin, mid = along ? (b.zMin + b.zMax) / 2 : (b.xMin + b.xMax) / 2;
      const from = along ? b.xMin : b.zMin, to = along ? b.xMax : b.zMax;
      if (along) box((from + to) / 2, R.tall - 0.07, mid, to - from, 0.14, R.thick + 0.1, STONE_LIT, STONE, STONE_LIT);
      else box(mid, R.tall - 0.07, (from + to) / 2, R.thick + 0.1, 0.14, to - from, STONE_LIT, STONE, STONE_LIT);
      for (let at = from + 0.3; at < to; at += 0.6)
        box(along ? at : mid, (R.tall - 0.14) / 2, along ? mid : at, 0.16, R.tall - 0.14, 0.16, STONE, STONE_DARK);
    } else stand(b, STONE, STONE_DARK, COPPER_DARK); // the housing
  }
  // A cornice under the housing and over it, and a frame round each face.
  box(0, G.y0 + 0.15, 0, G.half * 2 + 0.5, 0.3, G.half * 2 + 0.5, STONE_LIT, STONE, STONE_LIT);
  box(0, G.y1 - 0.15, 0, G.half * 2 + 0.5, 0.3, G.half * 2 + 0.5, STONE_LIT, STONE, COPPER_DARK);
  for (const c of LAKLOK_CLOCKS.slice(0, 4)) {
    const side = c.x !== 0, rim = c.w + 0.5, sign = Math.sign(c.x || c.z), at = sign * (G.half + 0.02);
    box(side ? at : 0, c.y, side ? 0 : at, side ? 0.06 : rim, rim, side ? rim : 0.06, BRONZE, BRONZE_DARK, BRONZE);
  }
  // The spire: copper steps, a mast, a ball.
  let y = G.y1;
  for (const [half, tall] of spire) { box(0, y + tall / 2, 0, half * 2, tall, half * 2, COPPER, COPPER_DARK, COPPER_LIT); y += tall; }
  box(0, y + mast / 2, 0, 0.14, mast, 0.14, BRONZE_DARK, BRONZE_DARK);
  box(0, y + mast + 0.2, 0, 0.5, 0.5, 0.5, BRONZE, BRONZE_DARK, BRONZE);
  // The bell: a beam across under the housing, a yoke, the bell in three rings, its clapper.
  box(0, G.y0 - 0.2, 0, G.half * 2 - 1.2, 0.4, 0.4, TIMBER, TIMBER, TIMBER);
  box(0, B.y + B.tall / 2 + 0.35, 0, 0.3, G.y0 - 0.4 - (B.y + B.tall / 2), 0.3, TIMBER, TIMBER);
  box(0, B.y + B.tall * 0.3, 0, B.wide * 0.55, B.tall * 0.4, B.wide * 0.55, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.1, 0, B.wide * 0.8, B.tall * 0.4, B.wide * 0.8, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.42, 0, B.wide, B.tall * 0.24, B.wide, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.62, 0, 0.2, 0.3, 0.2, BRONZE_DARK, BRONZE_DARK);
}

// 🕰️ Copenhagen's time, as a clock's hands: turns of the dial from twelve
// (0 … 1) for each hand, and the hour and minute as numbers.
const KBH = new Intl.DateTimeFormat('en-GB', { timeZone: 'Europe/Copenhagen', hour: '2-digit', minute: '2-digit', second: '2-digit', hourCycle: 'h23' });
export function laklokTime(ms = Date.now()) {
  const part = Object.fromEntries(KBH.formatToParts(new Date(ms)).map((p) => [p.type, Number(p.value)]));
  const h = part.hour % 24, m = part.minute, s = part.second;
  return { h, m, s, hour: ((h % 12) + m / 60) / 12, minute: (m + s / 60) / 60, second: s / 60 };
}

// 🌥️ The board's inks: laklok's tema is Copenhagen's sky on a dark ground
// (disks/common/laklok-tema.mjs `himmel`); this is that at one hour, fixed.
export const LAKLOK_INK = Object.freeze({ ground: '#101a2b', band: '#1b2c47', rule: '#2c4466', text: '#dfe9f5', handle: '#9fd0ff', dim: '#7089a8', note: '#ffe678' });

// 📨 Where the room's lines are read: AC's public endpoint, the same one the
// `laklok` piece and the chat tools read. On AC's own pages it is asked for
// beside the page; anywhere else (rax.ac, a local server) at AC by name.
export const LAKLOK_LIMIT = 24, LAKLOK_POLL_MS = 60_000; // (the endpoint keeps an answer two minutes: asking oftener says nothing new)
export function laklokAddress(where = globalThis.location, limit = LAKLOK_LIMIT) {
  const own = /(^|\.)aesthetic\.computer$/.test(where?.hostname || '');
  return `${own ? '' : 'https://aesthetic.computer'}/api/chat-messages?instance=clock&limit=${limit}`;
}
// Whether the window is live on this page, so the room can be written in from
// here (ac-window.mjs: a frame is read only from AC's own origin). Elsewhere
// stepping in opens the piece on aesthetic.computer in a tab of its own.
export const laklokWritesHere = (where = globalThis.location) => /(^|\.)aesthetic\.computer$/.test(where?.hostname || '');

// 🔤 A line in the board's letters. The face is MatrixChunky8's ASCII
// (chunky-font.mjs), so Danish is written as it is where there are no such
// letters (æ ae, ø oe, å aa), an accent is dropped, and what is left over (an
// emoji, another script) is one `*`. The window shows the line as written.
const SPELLED = { æ: 'ae', ø: 'oe', å: 'aa', Æ: 'Ae', Ø: 'Oe', Å: 'Aa', ß: 'ss', ð: 'd', Ð: 'D', þ: 'th', Þ: 'Th', '‘': "'", '’': "'", '“': '"', '”': '"', '–': '-', '—': '-', '…': '...' };
export function plain(text) {
  return String(text ?? '')
    .replace(/[æøåÆØÅßðÐþÞ‘’“”–—…]/g, (ch) => SPELLED[ch])
    .normalize('NFD').replace(/[̀-ͯ]/g, '')
    .replace(/\s+/g, ' ')
    .replace(/[^\x20-\x7e]+/g, '*')
    .trim();
}

// 📥 The endpoint's answer as the board's lines, oldest first: who and what,
// in the board's letters. A deleted line is left out (the endpoint masks it;
// the board does not say there was one), as is one with nothing to show.
export function laklokLines(body, limit = LAKLOK_LIMIT) {
  if (!Array.isArray(body?.messages)) return null;
  const lines = [];
  for (const m of body.messages) {
    if (!m || m.deleted || typeof m.text !== 'string') continue;
    const text = plain(m.text).slice(0, 160), from = plain(String(m.from || 'anon')).replace(/[^@A-Za-z0-9._-]/g, '').slice(0, 20) || 'anon';
    if (!text) continue;
    const at = Date.parse(m.when);
    lines.push({ from, text, at: Number.isFinite(at) ? at : 0 });
  }
  return lines.slice(-limit);
}

// 📐 Lines broken to a width, for a face with no wrapping of its own: the
// name, then the words after it, and what does not fit goes under, set in.
// `measure(text)` is the face's width of a text in pixels. → rows, each
// { x, text, name } (name: the row begins with a name that many letters long).
export function laklokRows(lines, { width, measure, indent = 6 }) {
  const rows = [];
  for (const { from, text } of lines) {
    let x = 0, row = from, name = from.length;
    for (let word of text.split(' ')) {
      // (A word wider than the board is cut where it runs out.)
      while (measure(word) > width - indent) {
        let k = word.length - 1;
        while (k > 1 && measure(word.slice(0, k)) > width - indent) k--;
        if (row) rows.push({ x, text: row, name });
        rows.push({ x: indent, text: word.slice(0, k), name: 0 });
        word = word.slice(k); row = ''; name = 0; x = indent;
      }
      const next = row ? `${row} ${word}` : word;
      if (measure(next) <= width - x) { row = next; continue; }
      rows.push({ x, text: row, name });
      row = word; name = 0; x = indent;
    }
    if (row) rows.push({ x, text: row, name });
  }
  return rows;
}

// How long ago, in a word or two.
export function ago(at, now = Date.now()) {
  const s = Math.max(0, Math.round((now - at) / 1000));
  if (!at) return '';
  if (s < 90) return 'now';
  if (s < 5400) return `${Math.round(s / 60)}m`;
  if (s < 129600) return `${Math.round(s / 3600)}h`;
  return `${Math.round(s / 86400)}d`;
}

// 📡 The board's reader. `tick(now, here)` each frame; it asks only while
// someone is in the room (`here`), at once on coming in and then every
// LAKLOK_POLL_MS, one question at a time, without credentials. What it last
// heard stays up if a question fails.
export function laklokFeed({ fetch = globalThis.fetch?.bind(globalThis), where = globalThis.location, poll = LAKLOK_POLL_MS } = {}) {
  let lines = [], status = 'waiting', askedAt = -Infinity, asking = false, wasHere = false, heardAt = 0;
  const feed = {
    lines: () => lines,
    status: () => status, // 'waiting' | 'reading' | 'heard' | 'quiet' (heard, and nobody has said anything) | 'unreached'
    heardAt: () => heardAt,
    writesHere: () => laklokWritesHere(where),
    tick(now, here) {
      if (here && !wasHere) askedAt = -Infinity; // (come in: ask now)
      wasHere = here;
      if (!here || asking || !fetch || now - askedAt < poll) return null;
      askedAt = now;
      asking = true;
      if (status === 'waiting') status = 'reading';
      return fetch(laklokAddress(where), { credentials: 'omit', cache: 'no-store' })
        .then((res) => (res.ok ? res.json() : null))
        .then((body) => {
          const got = laklokLines(body);
          if (!got) { if (!heardAt) status = 'unreached'; return; }
          lines = got;
          heardAt = Date.now();
          status = got.length ? 'heard' : 'quiet';
        })
        .catch(() => { if (!heardAt) status = 'unreached'; })
        .finally(() => { asking = false; });
    },
  };
  return feed;
}
