import { painter, textWidth } from './panel.mjs';

// 🩹 A frame that throws is caught, and the next one throws again: the picture
// stands still while the page is alive, which reads as a frozen build
// (2026-11-29: the debugging layer called a name its own function had
// shadowed, sixty times a second, and the setting was kept across reloads).
// This counts frames that fail in a row. After `shedAfter` it asks the client
// to put down what is optional (`shed`); if frames still fail at `alertAfter`
// it asks for the person to be told (`alert`). One good frame ends the run:
// `recovered` says what was shed, or `clear` takes the alert down.
export function frameGuard({ shed, recovered, alert, clear, shedAfter = 30, alertAfter = 150 }) {
  let streak = 0, shedWhat = null, alerted = false;
  return {
    get streak() { return streak; },
    ok() {
      if (!streak) return;
      if (alerted) clear?.();
      else if (shedWhat) recovered?.(shedWhat);
      streak = 0; shedWhat = null; alerted = false;
    },
    // True when this failure is worth a line in the console: the first of a run, then one in 300.
    failed(error) {
      streak++;
      if (streak === shedAfter) shedWhat = { what: shed?.(error) || null, error };
      if (streak === alertAfter) { alerted = true; alert?.(error); }
      return streak === 1 || streak % 300 === 0;
    },
  };
}

// Draw independently of the failed renderer, using the same pixel font and world grid.
export function errorPanel(text, hint, columns) {
  const size = columns >= 330 ? 3 : columns >= 160 ? 2 : 1;
  const limit = Math.max(32, columns - 12);
  const lines = [];
  for (const word of text.split(/\s+/)) {
    const last = lines.at(-1);
    if (last && textWidth(last + ' ' + word, size) <= limit) lines[lines.length - 1] += ' ' + word;
    else if (textWidth(word, size) <= limit) lines.push(word);
    else {
      let part = '';
      for (const ch of word) {
        if (part && textWidth(part + ch, size) > limit) { lines.push(part); part = ''; }
        part += ch;
      }
      if (part) lines.push(part);
    }
  }
  const width = Math.max(textWidth(hint), ...lines.map(l => textWidth(l, size))) + 12;
  const surface = painter(width, 10 * size * lines.length + (hint ? 13 : 0) + 8);
  surface.wipe(21, 23, 31).ink(242, 116, 91).box(0, 0, 2, surface.screen.height);
  lines.forEach((l, i) => surface.ink(255, 250, 233).write(l, {x: 6, y: 4 + i * 10 * size, size}));
  if (hint) surface.ink(255, 220, 112).write(hint, {x: 6, y: surface.screen.height - 12});
  return surface.screen;
}
