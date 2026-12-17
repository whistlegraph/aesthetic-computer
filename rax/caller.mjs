import { JEFFREY_HAIR } from './hair.mjs';

// 📞 Caller
// Whoever is speaking, in the corner: the game's lines are said in @jeffrey's
// voice (voice.mjs), and while one is said his picture is up at the top left
// with the words beside it, as a call comes in on a codec. The picture is
// drawn, not photographed: a pixel @jeffrey, thirty-two squares a side, from
// how he looks (brown hair to the jaw, parted and tucked; a long face; a pale
// button-down open over an orange tee). It blinks, its mouth moves as he
// speaks, and it opens wide and lifts its brows for a line that is shouted.
//
// A letter a square: . nothing, H h l the hair (dark, brown, a light strand),
// s S d the skin (lit, in shade, the jaw's edge), k ink (brows, pupils),
// e the white of an eye, i its iris, m M the mouth (lips, the dark inside),
// w W the shirt (lit, its folds and collar), o the tee.
const BASE = [
  '................................',
  '...........HHHHHHHHHH...........',
  '.........HHhhhhhhhhhhHH.........',
  '........HhhhhhllhhhhhhhH........',
  '.......HhhhhllhhhhhhhhhhH.......',
  '......HhhhhlhhhhhhhhhhhhhH......',
  '......HhhhhsssssssssshhhhH......',
  '.....HhhhhsssssssssssshhhhH.....',
  '.....HhhhsssssssssssssshhhH.....',
  '.....HhhhsssssssssssssshhhH.....',
  '.....HhhhsskkksssskkksshhhH.....',
  '.....HhhhsseiksssseiksshhhH.....',
  '.....HhhhsSsssssSsssssShhhH.....',
  '.....HhhhssssssSSssssssshhH.....',
  '.....HhhhsssssSSSSsssssshhH.....',
  '......HhhsssssssssssssshhH......',
  '......HhhssssmmmmmmsssshhH......',
  '......HhhhsssSmmmmSssshhhH......',
  '.......HhhsssssssssssshhH.......',
  '.......HhhhdsssssssssdhhhH......',
  '........HhhhddssssssddhhhH......',
  '........Hhhh.ddddddd.hhhH.......',
  '.........Hhh..SSSSSS..hhH.......',
  '.........Hh...ssssss...hH.......',
  '..........H..WssssssW..H........',
  '........WWWWWWooooooWWWWWW......',
  '......WWwwwwWWWooooWWWwwwwWW....',
  '.....WwwwwwwwWWWooWWWwwwwwwwW...',
  '....WwwwwwwwwwwWWWWwwwwwwwwwwW..',
  '...WwwwwwwwwwwwwWWwwwwwwwwwwwwW.',
  '...WwwwwwwwwwwwwWWwwwwwwwwwwwwW.',
  '...WwwwwwwwwwwwwWWwwwwwwwwwwwwW.',
];
export const CALLER_SIZE = BASE.length;
export const CALLER_INK = {
  ...JEFFREY_HAIR,
  s: 0xf2cdae, S: 0xdba887, d: 0xb9825f,
  k: 0x1c1512, e: 0xffffff, i: 0x4f9a92,
  m: 0xb8574c, M: 0x4d1717,
  w: 0xdfe4ec, W: 0xa9b2c2, o: 0xe98a3e,
};
export const CALLER_GROUND = 0x10222b; // the glass behind him
const put = (rows, r, from, text) => { rows[r] = rows[r].slice(0, from) + text + rows[r].slice(from + text.length); };
// The picture this moment: { open: the mouth is open, blink: the eyes are shut, loud: the line is shouted }.
export function callerRows({ open = false, blink = false, loud = false } = {}) {
  const rows = BASE.slice();
  if (blink) { put(rows, 11, 11, 'SSS'); put(rows, 11, 18, 'SSS'); }
  if (loud) { // brows up a square, and the eyes wide under them
    put(rows, 9, 11, 'kkk'); put(rows, 9, 18, 'kkk');
    put(rows, 10, 11, blink ? 'sss' : 'eee'); put(rows, 10, 18, blink ? 'sss' : 'eee');
  }
  if (open && loud) { put(rows, 15, 13, 'mmmmmm'); put(rows, 16, 13, 'MMMMMM'); put(rows, 17, 13, 'MMMMMM'); put(rows, 18, 13, 'mmmmmm'); }
  else if (open) { put(rows, 16, 13, 'mMMMMm'); put(rows, 17, 13, 'SmmmmS'); }
  return rows;
}
// A line that is shouted (a streak's, anything with a mark of it).
export const callerLoud = (text) => /kill|blast|break|!/i.test(String(text || ''));
// The words, broken into lines no longer than `columns` letters.
export function callerLines(text, columns = 26) {
  const lines = [];
  let line = '';
  for (const word of String(text || '').split(/\s+/).filter(Boolean)) {
    if (line && (line + ' ' + word).length > columns) { lines.push(line); line = word; }
    else line = line ? line + ' ' + word : word;
  }
  if (line) lines.push(line);
  return lines;
}
