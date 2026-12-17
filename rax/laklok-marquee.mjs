// The bowl listens to Laklok. It never sends the player's token or chat.
import { partitionChat, heardLine, PARTITION_CHAT_MAX } from './partition-chat.mjs';
import { WALK } from './bowl-walk.mjs';
import { glyphRows } from './handle-font.mjs';
import { model, textSet } from './paint.mjs';

const CLOCK_ROOM = { host: 'chat-clock.aesthetic.computer' };

export function laklokFeed({ Socket, now } = {}) {
  // Keep a few predecessors so deleting the top line reveals the prior one.
  let recent = [];
  function append(message) {
    const line = heardLine(message);
    if (!line) return;
    if (message.id) recent = recent.filter(row => row.id !== message.id);
    recent.push({ id: message.id, who: line.handle ? '@' + line.handle : line.name,
      text: line.text.slice(0, PARTITION_CHAT_MAX) });
    if (recent.length > 4) recent.shift();
  }
  const chat = partitionChat({ Socket, now, receive(type, data) {
    if (type === 'connected') {
      recent = [];
      if (Array.isArray(data?.messages)) {
        // History arrives oldest first. Only format the most recent visible rows.
        for (let i = data.messages.length - 1; i >= 0 && recent.length < 4; i--) {
          append(data.messages[i]);
        }
        recent.reverse();
      }
    } else if (type === 'message') append(data);
    else if (data?.id && (type === 'message:edit' || type === 'message:delete')) {
      const index = recent.findIndex(row => row.id === data.id);
      if (index < 0) return;
      const edit = type === 'message:edit' && heardLine(data);
      if (edit) recent[index] = { ...recent[index], text: edit.text.slice(0, PARTITION_CHAT_MAX) };
      else recent.splice(index, 1);
    }
  } });
  return {
    tick(active) {
      chat.tick(active ? CLOCK_ROOM : null);
      if (!chat.open && recent.length) recent = [];
    },
    get line() { return chat.open ? recent.at(-1) : null; },
  };
}

// A single reusable strip. In Rax, right is -X when looking down +Z.
// Rotate the mesh around the bowl instead of re-laying each pixel every frame.
export function buildMarquee({ who, text }) {
  const radius = WALK.railAt - .09, turn = 2 * Math.PI;
  const author = textSet(who, true), body = textSet(text, true);
  const columns = author.width + body.width + 22;
  const repeats = Math.max(1, Math.round(turn * radius / (.102 * columns)));
  const step = turn / (columns * repeats);
  return model(({ quad }) => {
    function panel(a, b, low, high, r, color) {
      const point = (angle, h) => [-r * Math.sin(angle), WALK.y + h, r * Math.cos(angle)];
      quad(point(a, low), point(b, low), point(b, high), point(a, high), color);
    }
    for (let i = 0; i < WALK.cells; i++) {
      const a = i * turn / WALK.cells, b = (i + 1) * turn / WALK.cells;
      panel(a, b, .045, .91, radius, 0x101527);
      panel(a, b, .025, .045, radius, 0x36b7bb);
    }
    function lights(rows, start, color) {
      rows.forEach((bits, row) => {
        const top = .91 - row * .086;
        for (let x = 0; bits; x++, bits >>>= 1) if (bits & 1) {
          const a = (start + x) * step;
          panel(a, a + step * .86, top - .074, top, radius - .018, color);
        }
      });
    }
    function write(run, start, color) {
      for (const { ch, cell } of run.letters) lights(glyphRows[ch] || glyphRows['?'], start + cell, color);
    }
    for (let i = 0; i < repeats; i++) {
      const start = i * columns;
      lights([0, 0, 10, 31, 31, 14, 4], start, 0xff65ab);
      write(author, start + 11, 0x64fff0);
      write(body, start + 16 + author.width, 0xffd24e);
    }
  });
}
