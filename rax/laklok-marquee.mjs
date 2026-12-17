// The Gib Rooms listen to Laklok without sending the player's token or chat.
import { partitionChat, heardLine, PARTITION_CHAT_MAX } from './partition-chat.mjs';
import { chamber, shaft } from './midlife.mjs';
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

// One wall-wide sign beneath the shirts. Model it in font pixels and scale
// the whole fixture to the room. The two side walls mask the moving ends.
const columns = 152, columnsPerSecond = 21;
function panel(flash) {
  return model(({ rect }) => {
    const edge = flash ? 0xff89c6 : 0x36b7bb, rim = flash ? 1 : .6;
    rect(-columns/2, -6, 0, columns, 12, 0x101527);
    rect(-columns/2, 6, 0, columns, rim, edge);
    rect(-columns/2, -6-rim, 0, columns, rim, edge);
  });
}
const trim = panel(false), pulse = panel(true);
const strips = new WeakMap();

// Give each post its natural width. Only posts crossing the wall are drawn,
// and long messages can scroll all the way through without shrinking.
function strip(lines, start) {
  let width = 0;
  const posts = lines.map(({who, text:body}) => {
    const author = textSet(who, true), words = textSet(body, true);
    const left = width + 3; // Split the space between posts across the seam.
    const right = left + 16 + author.width + words.width;
    width = right + 3;
    const mesh = model(({rect, text}) => {
      // Facing the rack, screen right is -X.
      const heart = 0xff65ab;
      rect(-2, 2, 0, 1, 1, heart);
      rect(-4, 2, 0, 1, 1, heart);
      rect(-5, 0, 0, 5, 2, heart);
      rect(-4, -1, 0, 3, 1, heart);
      rect(-3, -2, 0, 1, 1, heart);
      const write = (run, x, ink) => {
        for (const {ch, cell} of run.letters) text(ch, x + cell + 2.5, 3, 0, 1, ink, true);
      };
      write(author, 11, 0x64fff0);
      write(words, 16 + author.width, 0xffd24e);
    });
    return { mesh, left, right };
  });
  return { posts, width, start };
}

export function drawMarquee(p, state, display, now, still) {
  if (state.phase !== 'hall' || !display?.lines.length) return;
  let tape = strips.get(display);
  if (!tape) {
    tape = strip(display.lines, now);
    strips.set(display, tape);
  }
  const air = state.kind === 'air', room = air ? shaft : chamber;
  const unit = 2 * room.width / columns;
  const y = air ? shaft.exit.y + 1.1 : -2.95;
  const z = room.end - .18;
  p.draw(!still && now < display.flashUntil ? pulse : trim, 0, y, z, 0, 0, unit);
  // Start with the newest handle in view. A new post brings it back to
  // the left edge. With reduced motion the first window stays put.
  const seconds = still ? 0 : Math.max(0, now - tape.start - 900) / 1000;
  const offset = seconds * columnsPerSecond % tape.width;
  for (let x = -offset; x < columns; x += tape.width) {
    for (const post of tape.posts) {
      if (x + post.right <= 0 || x + post.left >= columns) continue;
      p.draw(post.mesh, room.width - (x + post.left) * unit, y, z - .012, 0, 0, unit);
    }
  }
}
