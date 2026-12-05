// 📋 The board in the laklok room (laklok.mjs): the Laer Klokken chat's last
// lines, newest at the foot, for anyone standing there. It is read only: it
// hears no pointer and no key. Writing is done in the window beside it.
// The host gives `laklok` (laklok.mjs laklokFeed): lines(), status(), writesHere().
import { LAKLOK_INK as INK, laklokRows, ago } from '../laklok.mjs';

const HEAD = 24, FOOT = 22, PAD = 5, ROW = 10;

function paint({ wipe, ink, text, screen, laklok }) {
  const { width, height } = screen;
  wipe(INK.ground);
  // The head: the room's name, and how long ago its last line was said.
  ink(INK.band).box(0, 0, width, HEAD);
  ink(INK.text).write('laklok', { x: PAD, y: 4, size: 2 });
  const lines = laklok.lines(), last = lines[lines.length - 1];
  const stamp = last ? ago(last.at) : '';
  if (stamp) ink(INK.dim).write(stamp, { x: width - PAD - text.width(stamp), y: 9 });
  ink(INK.rule).box(0, HEAD, width, 1);

  // The foot: how to write here. Nothing on this board can be pressed.
  const top = height - FOOT;
  ink(INK.rule).box(0, top, width, 1);
  ink(INK.band).box(0, top + 1, width, FOOT - 1);
  const how = laklok.writesHere() ? ['step in to the big screen to write', 'with your aesthetic.computer handle'] : ['to write: aesthetic.computer/laklok', 'this board is only for reading'];
  how.forEach((line, k) => ink(k ? INK.dim : INK.note).write(line, { x: PAD, y: top + 3 + k * 9 }));

  // The lines, as many of the newest as fit, the last one lowest.
  const status = laklok.status();
  if (!lines.length) {
    const say = status === 'unreached' ? 'laklok cannot be reached' : status === 'quiet' ? 'nobody has said anything' : 'listening';
    ink(INK.dim).write(say, { x: PAD, y: HEAD + 8 });
    return;
  }
  const room = Math.floor((top - HEAD - 6) / ROW);
  const rows = laklokRows(lines, { width: width - PAD * 2, measure: (t) => text.width(t) }).slice(-room);
  let y = top - 4 - rows.length * ROW;
  for (const row of rows) {
    const x = PAD + row.x;
    if (row.name) {
      const name = row.text.slice(0, row.name);
      ink(INK.handle).write(name, { x, y });
      ink(INK.text).write(row.text.slice(row.name), { x: x + text.width(name) + 1, y });
    } else ink(INK.text).write(row.text, { x, y });
    y += ROW;
  }
}

export { paint };
