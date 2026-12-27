// The Gib Shop has two sides. Real things are printed and shipped in a box.
// Virtual things are worn in rax, on the screen. Each has a mark that sits
// in a line of small type, on the tags, the name plates and the signs.
import { smallGlyphs } from './paint.mjs';

export const REAL_MARK='\ue0b0', VIRTUAL_MARK='\ue0b1';
const mark=rows=>({advance:rows[0].length+1,rects:rows.flatMap((row,y)=>
  [...row.matchAll(/#+/g)].map(m=>({left:m.index,right:m.index+m[0].length,y:-y,h:1})))});
// A taped carton with a shipping label.
smallGlyphs[REAL_MARK]=mark([
  '.#######.',
  '#..###..#',
  '#########',
  '#..###..#',
  '#...#...#',
  '#.......#',
  '#....##.#',
  '#########',
]);
// A face on a screen.
smallGlyphs[VIRTUAL_MARK]=mark([
  '#########',
  '#.......#',
  '#..#.#..#',
  '#.......#',
  '#.#...#.#',
  '#..###..#',
  '#########',
  '..#####..',
]);
// Only things with a print file can go in a box.
export const isReal=item=>!!(item.color || item.printfile);
export const markOf=item=>isReal(item) ? REAL_MARK : VIRTUAL_MARK;
