import { episodeSpeaker, subtitleInks } from './episode-speech.mjs';
import { glyphs } from './chunky-font.mjs';
import { glyphRows } from './handle-font.mjs';
// Phrase boundaries follow the recorded performances, relative to each room cue.
const dialogue = {
  roof: [2.35, [0, 'Who put a skatepark on the roof?']],
  board: [3, [0, 'I don’t know.'], [1.28, 'They left us a board, though.']],
  mount: [3.65, [0, 'Walk up to it and tap Y.'], [2.32, 'Now you’re riding.']],
  push: [
    6.75,
    [0, 'Push the left stick forward.'],
    [1.92, 'Hear that?'],
    [2.72, 'Every kick gives you a little speed.'],
    [4.8, 'Let go and you coast.'],
  ],
  bank: [
    5.75,
    [0, 'Lean into the turn.'],
    [1.84, 'Hold forward through the bottom of the bowl'],
    [3.76, 'to pump up the other wall.'],
  ],
  ollie: [4.25, [0, 'Want a higher ollie?'], [1.44, 'Hold B to crouch, then tap A.']],
  flip: [
    4.18,
    [0, 'Once you’re in the air,'],
    [1.2, 'flick the stick left.'],
    [2.8, 'There’s your kickflip.'],
  ],
  double: [3.8, [0, 'Come off the lip with enough speed'], [1.84, 'and you’ve got time for two.']],
  out: [2, [0, 'So how do we get down?']],
  end: [1.86, [0, 'I’m taking the elevator.']],
};
// The timestamp uses the take's room ticks, including during a seek or speed ramp.
const pacific = new Intl.DateTimeFormat('en-CA', {
  timeZone: 'America/Los_Angeles', year: 'numeric', month: '2-digit', day: '2-digit',
  hourCycle: 'h23', hour: '2-digit', minute: '2-digit', second: '2-digit',
});
let lastSecond, lastStamp;
function tapeStamp(epoch) {
  const second = Math.floor(epoch / 1000);
  if (second !== lastSecond) {
    const p = Object.fromEntries(pacific.formatToParts(second * 1000).map(({type, value}) => [type, value]));
    lastStamp = [p.year + '-' + p.month + '-' + p.day, p.hour + ':' + p.minute + ':' + p.second + ' Pt'];
    lastSecond = second;
  }
  return lastStamp;
}

export function episodeGraphics(show, tick, hz, filmedAt) {
  const cue = show.cue;
  const age = cue ? (tick - cue.at) / hz : -1;
  let text = '';
  if (age >= 0) {
    const timed = dialogue[cue.id];
    if (timed) {
      if (age < timed[0]) text = timed.slice(1).findLast(([at]) => at <= age)?.[1] || '';
    } else if (age < (cue.seconds ?? 3)) text = cue.text;
  }
  const lens = show.cameras?.[show.active];
  const graphics = { text, speaker: text ? episodeSpeaker(cue) : '' };
  if (Number.isFinite(filmedAt)) graphics.stamp = tapeStamp(filmedAt + (tick - show.start) * 1000 / hz);
  if (lens?.focalLength >= 50 && (lens.framingDistance ?? lens.focusDistance) < 2.2) graphics.closeUp = true;
  return graphics;
}

// Seven-segment amber LEDs, aligned to the upper right of the camera picture.
const segments = [[1,0,3,1],[4,1,1,3],[4,5,1,3],[1,8,3,1],[0,5,1,3],[0,1,1,3],[1,4,3,1]];
const digits = ['abcdef','bc','abdeg','abcdg','bcfg','acdfg','acdefg','abc','abcdefg','abcdfg'];
const symbols = { '-': 'g', P: 'abefg', t: 'defg' };
function stampInk(width, height, rows, rect) {
  const unit = Math.min(width / 355, height / 200), right = width * 0.968;
  rows.forEach((text, line) => {
    const y = height * 0.042 + line * 12 * unit;
    const advance = ch => ch === ':' || ch === ' ' ? 3 : 6;
    const span = Array.from(text).reduce((w,ch) => w + advance(ch), 0);
    const left = right - span * unit;
    for (const shadow of [true, false]) {
      let x = left;
      for (const ch of text) {
        const bars = ch === ':' ? [[0,2,1,1],[0,6,1,1]] :
          Array.from(digits[ch] || symbols[ch] || '', s => segments[s.charCodeAt(0)-97]);
        const edge = shadow ? 0.6 : 0;
        for (const [dx,dy,w,h] of bars) rect(x+(dx-edge)*unit,y+(dy-edge)*unit,
          (w+2*edge)*unit,(h+2*edge)*unit,shadow ? 0x2d170e : 0xffbd60);
        x += advance(ch) * unit;
      }
    }
  });
}

// 🌈 A sung word's colour: each word of a line takes the next of these in turn.
const WORD_INKS = [0xff9a76, 0xffe066, 0x8ff0a4, 0x80d9ff, 0xc9a7ff, 0xff8fc7];
const wordInk = (i) => WORD_INKS[((i % WORD_INKS.length) + WORD_INKS.length) % WORD_INKS.length];
const shade = (c, k) => (Math.round((c >> 16 & 255) * k) << 16) | (Math.round((c >> 8 & 255) * k) << 8) | Math.round((c & 255) * k);

// Spoken captions share font_1 with the handle. Its ten rows start at the
// top of the line and bit zero is the left edge. Episode art keeps its font.
const speechGlyphs = Object.fromEntries(Object.entries(glyphRows).map(([ch, rows]) =>
  [ch, [6, 10, 0, -2, 6, rows]]));

// When a release wraps, give a name like Butterfly Cosplayer its own
// phrase and carry short connecting words over to the following phrase.
function releaseBreak(words, first, end) {
  if (end > first+1 && /^[A-Z]/.test(words[end-1]) && /^[A-Z]/.test(words[end])) return end-1;
  for (let i=end; i>first+1; i--)
    if (/^(and|as|on|at|in|for|from|into|to|with|while|when|after|before|by)$/i.test(words[i])) return i;
  return end;
}

export function episodeInk(width, height, graphics, rect) {
  if (graphics?.stamp) stampInk(width, height, graphics.stamp, rect);
  if (!graphics?.text) return;
  const sung = Number.isInteger(graphics.said);
  const font = sung ? speechGlyphs : glyphs;
  const letters = (text) => Array.from(text.replaceAll('’', "'"), c => font[c] || font['?']);
  const bit = col => sung ? 1 << col : 128 >> col;
  const measure = (text) => letters(text).reduce((sum, ch) => sum + ch[4], 0);
  const words = graphics.text.split(/\s+/);
  // Live chat gets one short phrase at a time. Keep word indices global
  // so the highlight and colors carry across phrase boundaries.
  const unit = sung ? Math.max(1, Math.round(Math.min(width, height) / 180))
    : Math.min(height / 75, width / 92);
  const maxWidth = width * (sung ? .76 : .87);
  let lines = [graphics.text], firstWord = 0;
  if (sung) {
    const space = measure(' ');
    let span = 0, end = 0;
    while (end < words.length) {
      const advance = measure(words[end]);
      if (span && (span + space + advance) * unit > maxWidth) {
        if (graphics.release) end = releaseBreak(words,firstWord,end);
        if (end > graphics.said) break;
        firstWord = end;
        span = 0;
        continue;
      }
      span += (span ? space : 0) + advance;
      end++;
    }
    lines[0] = words.slice(firstWord, end).join(' ');
  } else if (words.length > 1 && measure(graphics.text) * unit > maxWidth) {
    let best = Infinity;
    for (let i = 1; i < words.length; i++) {
      const pair = [words.slice(0, i).join(' '), words.slice(i).join(' ')];
      const span = Math.max(...pair.map(measure));
      if (span < best) {
        lines = pair;
        best = span;
      }
    }
  }
  const size = Math.min(unit, maxWidth / Math.max(...lines.map(measure)));
  const blockHeight = lines.length * 10 * size;
  // 🗣️ A line said aloud in the room (client.mjs voxLine) carries `said`, the index of the word being spoken: it sits low, under the arms, and its words take their colours one by one.
  const center = graphics.closeUp ? 0.91 : sung ? 0.86 : 0.68;
  const top = Math.min(height * center - blockHeight / 2, height * 0.98 - blockHeight);
  const plain = subtitleInks[graphics.speaker] ?? 0xfff9ee;
  // (Sung: the word being said stands on a plate of its own colour, darkened; the words already said keep their colours; the ones to come wait in grey.)
  if (sung) {
    let word = firstWord;
    for (const [line, text] of lines.entries()) {
      let x = (width - measure(text) * size) / 2;
      for (const part of text.split(' ')) {
        const span = measure(part) * size;
        if (word === graphics.said) rect(x - 2 * size, top + (line * 10 - 1.5) * size, span + 3 * size, 11 * size, shade(wordInk(word), 0.3));
        x += span + measure(' ') * size;
        word++;
      }
    }
  }
  // Paint the whole outline first so adjacent strokes stay joined.
  for (const outline of [true, false]) {
    const edge = outline ? Math.max(0.65, size * 0.46) : 0;
    let word = firstWord;
    for (const [line, text] of lines.entries()) {
      let x = (width - measure(text) * size) / 2;
      const shown = Array.from(text);
      for (const [at, [w, h, dx, dy, advance, rows]] of letters(text).entries()) {
        if (shown[at] === ' ') word++;
        const ink = !sung ? plain : word > graphics.said ? 0x8d8798 : word === graphics.said ? 0xfffdf4 : wordInk(word);
        for (let row = 0; row < h; row++) {
          for (let col = 0; col < w; ) {
            if (!(rows[row] & bit(col))) {
              col++;
              continue;
            }
            const start = col++;
            while (col < w && rows[row] & bit(col)) col++;
            rect(
              x + (dx + start) * size - edge,
              top + (line * 10 + 8 - h - dy + row) * size - edge,
              (col - start) * size + 2 * edge,
              size + 2 * edge,
              outline ? 0x16101c : ink,
            );
          }
        }
        x += advance * size;
      }
      word++;
    }
  }
}

export function paintEpisodeHud(ctx, w, h, g) {
  ctx.clearRect(0, 0, w, h);
  episodeInk(w, h, g, (x, y, width, height, color) => {
    ctx.fillStyle = '#' + color.toString(16).padStart(6, '0');
    ctx.fillRect(
      Math.round(x),
      Math.round(y),
      Math.round(x + width) - Math.round(x),
      Math.round(y + height) - Math.round(y),
    );
  });
}

export function episodeAnnouncer(game) {
  const captions = document.createElement('span');
  captions.setAttribute('aria-live', 'polite');
  captions.setAttribute('aria-atomic', 'true');
  captions.style.cssText = 'position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%)';
  game.after(captions);
  return (g) => {
    const spoken = g?.text ? g.speaker + '. ' + g.text : '';
    if (captions.textContent !== spoken) captions.textContent = spoken;
  };
}
