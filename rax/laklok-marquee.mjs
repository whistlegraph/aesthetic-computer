// The bowl listens to Laklok. It never sends the player's token or chat.
import { partitionChat, heardLine, PARTITION_CHAT_MAX } from './partition-chat.mjs';
import { WALK } from './bowl-walk.mjs';
import { glyphRows } from './handle-font.mjs';
import { model, textSet } from './paint.mjs';

const CLOCK_ROOM = { host: 'chat-clock.aesthetic.computer' };
const LIMIT = 4, FLASH_MS = 520;

function row(message) {
  const line = heardLine(message);
  if (line) return { id: message.id, who: line.handle ? '@' + line.handle : line.name,
    text: line.text.slice(0, PARTITION_CHAT_MAX) };
}

export function laklokFeed({ Socket, now = () => performance.now() } = {}) {
  // Replace the snapshot only when visible content changes. The renderer
  // caches the strip by identity, including across the end of a flash.
  let display = null;
  const chat = partitionChat({ Socket, now, receive(type, data) {
    if (type === 'connected') {
      const lines = [];
      if (Array.isArray(data?.messages)) {
        for (let i = data.messages.length - 1; i >= 0 && lines.length < LIMIT; i--) {
          const next = row(data.messages[i]);
          if (next && (!next.id || !lines.some(line => line.id === next.id))) lines.push(next);
        }
      }
      display = lines.length ? { lines, flashUntil: 0 } : null;
      return;
    }
    const lines = display?.lines || [];
    const index = data?.id ? lines.findIndex(line => line.id === data.id) : -1;
    if (type === 'message' && index < 0) {
      const next = row(data);
      if (!next) return;
      // Treat a burst as one pulse, even on a busy clock.
      const at = now(), until = display?.flashUntil || 0;
      display = { lines: [next, ...lines.slice(0, LIMIT - 1)],
        flashUntil: until && at < until + 500 ? until : at + FLASH_MS };
    } else if (index >= 0 && (type === 'message:edit' || type === 'message:delete')) {
      const edit = type === 'message:edit' && row(data);
      const updated = lines.slice();
      if (edit) updated[index] = { ...lines[index], text: edit.text };
      else updated.splice(index, 1);
      display = updated.length ? { ...display, lines: updated } : null;
    }
  } });
  return {
    tick(active) {
      chat.tick(active ? CLOCK_ROOM : null);
      if (!chat.open) display = null;
    },
    get display() { return chat.open ? display : null; },
  };
}

// Inside the upper opening, between the middle bar and the handhold.
// Tilt the face toward a reader looking down from the walkway.
const radius = WALK.railAt - .18, bottom = WALK.y + .59, turn = 2 * Math.PI;
const height = .30, dot = .028;
const capacity = Math.floor(turn * radius / .034);
const gap = 22;

export function marqueeRuns(lines) {
  const runs = lines.map(({who, text}) => ({ author: textSet(who, true), body: textSet(text, true), text }));
  // Short posts give their unused columns to longer ones. Keep a readable
  // dot pitch even when all four lines are at the chat length limit.
  let left = capacity - runs.reduce((n, run) => n + run.author.width + gap, 0);
  const shortest = [...runs].sort((a,b) => a.body.width - b.body.width);
  shortest.forEach((run, i) => {
    const width = Math.floor(left / (runs.length - i));
    if (run.body.width > width) {
      let lo = 0, hi = run.text.length;
      while (lo + 1 < hi) {
        const mid = (lo + hi) >> 1;
        if (textSet(run.text.slice(0, mid) + '...', true).width <= width) lo = mid;
        else hi = mid;
      }
      run.body = textSet(run.text.slice(0, lo).trimEnd() + '...', true);
    }
    left -= run.body.width;
  });
  return runs;
}

function panel(quad, a, b, low, high, r, color) {
  const point = (angle, h) => {
    const reach = r + h * .33;
    return [-reach * Math.sin(angle), bottom + h, reach * Math.cos(angle)];
  };
  quad(point(a, low), point(b, low), point(b, high), point(a, high), color);
}

// Only the narrow edges light up. The letters never blink out.
export function marqueeBorder(flash) {
  return model(({ quad }) => {
    const color = flash ? 0xff89c6 : 0x36b7bb, width = flash ? .023 : .009;
    for (let i = 0; i < WALK.cells; i++) {
      const a = i * turn / WALK.cells, b = (i + 1) * turn / WALK.cells;
      panel(quad, a, b, -width, 0, radius, color);
      panel(quad, a, b, height, height + width, radius, color);
    }
  });
}

// In Rax, right is -X when looking down +Z. Rotate one cached mesh.
export function buildMarquee(lines) {
  if (!lines.length) return null;
  const runs = marqueeRuns(lines);
  const columns = runs.reduce((n, run) => n + run.author.width + run.body.width + gap, 0);
  const repeats = Math.max(1, Math.round(capacity / columns));
  const step = turn / (columns * repeats);
  return model(({ quad }) => {
    for (let i = 0; i < WALK.cells; i++) {
      panel(quad, i * turn / WALK.cells, (i + 1) * turn / WALK.cells, 0, height, radius, 0x101527);
    }
    function lights(rows, start, color) {
      rows.forEach((bits, row) => {
        const top = (height + 10 * dot) / 2 - row * dot;
        for (let x = 0; bits; x++, bits >>>= 1) if (bits & 1) {
          const a = (start + x) * step;
          // One face per horizontal stroke, keeping the denser lettering cheap.
          while (bits & 2) { x++; bits >>>= 1; }
          panel(quad, a, (start + x + .96) * step, top - dot * .96, top, radius - .005, color);
        }
      });
    }
    function write(run, start, color) {
      for (const { ch, cell } of run.letters) lights(glyphRows[ch] || glyphRows['?'], start + cell, color);
    }
    let start = 0;
    for (let i = 0; i < repeats; i++) {
      for (const {author, body} of runs) {
        lights([0, 0, 10, 31, 31, 14, 4], start, 0xff65ab);
        write(author, start + 11, 0x64fff0);
        write(body, start + 16 + author.width, 0xffd24e);
        start += author.width + body.width + gap;
      }
    }
  });
}
