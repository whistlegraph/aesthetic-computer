// 🔔 Laklok in rax: the Laer Klokken chat (the `laklok` piece, laklok.com) as
// a room of its own, `rax.ac/~laklok`. It is a room made by name (world.mjs:
// outside the lattice, on its own platform, its own authority), with two
// screens on its north side:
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

export const LAKLOK = 'laklok';
// Other words that mean this room (`rax.ac/~laer-klokken`), as AC's own
// `laer-klokken` piece is another word for `laklok`.
export const LAKLOK_WORDS = Object.freeze(['laer-klokken', 'klokken']);
export const laklokRoom = (word) => (word === LAKLOK || LAKLOK_WORDS.includes(word) ? LAKLOK : null);

// 🪟 The window and 📋 the board: the middle of each face in the room's
// metres (a room made by name is 16 m square; yaw 0 faces south, as a
// kiosk's does). They stand side by side, 5 m north of the middle.
export const LAKLOK_WINDOW = Object.freeze({ id: 'ac-laklok', piece: LAKLOK, rooms: [LAKLOK], x: 1.3, y: 1.9, z: 5, yaw: 0, w: 4.8, h: 3, cols: 320, rows: 200 });
export const LAKLOK_BOARD = Object.freeze({ id: 'laklok-board', x: -2.9, y: 1.9, z: 5, yaw: 0, w: 2.4, h: 3, cols: 192, rows: 240, deep: 0.08 });

// 🧍 Bodies arrive in rows south of the middle, facing the screens: the first in the middle, the next to either side of it.
export const laklokSpawn = (seat) => ({ x: (seat % 2 ? 1 : -1) * (0.55 + Math.floor((seat % 8) / 2) * 1.1), z: -1.5 - Math.floor(seat / 8) * 1.2, yaw: 0 });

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
