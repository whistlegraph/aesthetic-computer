// ✳️ rax's own symbols: small marks drawn by hand, eight squares a side, for
// what the screen says in a picture (a goal's word, a boss's name, the
// battery, the country a room is kept in). They are rax's, not a font's and
// not the emoji set's (2026-11-28, @jeffrey: "id prefer my own custom symbols
// over emoji for rax"). Rows from the top; a letter is an ink:
//   #  the symbol's own colour, handed in where it is drawn
//   o  white     k  dark     r  red     b  blue     y  yellow     g  grey
// Add one by drawing it here. Nothing else needs to know its name.
export const SYMBOL_INKS = { o: 0xffffff, k: 0x10131c, r: 0xff5a5f, b: 0x3b6cff, y: 0xffe066, g: 0x8b90a0 };
export const SYMBOLS = {
  // a gun, from its side: to be taken up
  gun: ['........', '#######g', '#######.', '.##k#...', '.##.....', '.##.....', '........', '........'],
  // a head, jaw open: what comes out of the tower
  head: ['.######.', '########', '#ok##ok#', '########', '##kkkk##', '#okokok#', '.#kkkk#.', '..####..'],
  // a glass with its sand run half through: wait
  wait: ['########', '.#yyyy#.', '..#yy#..', '...##...', '...##...', '..#.y#..', '.#.yyy#.', '########'],
  // a skull: more than one ended by one shot
  skull: ['.######.', '########', '#kk##kk#', '#kk##kk#', '###kk###', '.######.', '.#k#k#k.', '.######.'],
  // a lock: signing in
  lock: ['..####..', '.#....#.', '.#....#.', '########', '###kk###', '###kk###', '########', '........'],
  // a plug and its two pins: the wire
  plug: ['..#..#..', '..#..#..', '.######.', '.######.', '.######.', '..####..', '...##...', '...##...'],
  // a pointer: click
  click: ['#.......', '##......', '###.....', '####....', '#####...', '###.....', '#.##....', '...##...'],
  // 🫳 a pat: a finger over the glass and on it, and a mouse with its button up and down (two pictures each, shown in turn beside the word)
  'pat-hand-0': ['...#....', '...#....', '...##...', '..####..', '.#####..', '.#####..', '..###...', '........'],
  'pat-hand-1': ['........', '.#.#.#..', '...#....', '...##...', '..####..', '.#####..', '.#####..', '..###...'],
  'pat-mouse-0': ['.######.', '#..#...#', '#..#...#', '########', '#......#', '#......#', '#......#', '.######.'],
  'pat-mouse-1': ['.######.', '####...#', '####...#', '########', '#......#', '#......#', '#......#', '.######.'],
  // a controller, two grips and its buttons: one is plugged in
  pad: ['........', '.######.', '########', '#k#gg#r#', '########', '###..###', '##....##', '........'],
  // a tooth with two roots: Brass Molar
  tooth: ['.##..##.', '########', '########', '########', '.######.', '.##..##.', '.##..##.', '.#....#.'],
  // a cell, as full as it is (drawn over by its level where it is used)
  battery: ['........', '########.', '#......#.', '#......##', '#......##', '#......#.', '########.', '........'],
  // the flag of the country the room is kept in
  us: ['bbbbrrrr', 'bobboooo', 'bbbbrrrr', 'oooooooo', 'rrrrrrrr', 'oooooooo', 'rrrrrrrr', '........'],
};
// Each square of a symbol: f(column, row, ink) for every one that is drawn.
export function symbolSquares(name, color, f) {
  const rows = SYMBOLS[name];
  if (!rows) return false;
  rows.forEach((row, r) => { for (let c = 0; c < row.length; c++) { const ch = row[c]; if (ch !== '.') f(c, r, ch === '#' ? color : SYMBOL_INKS[ch] ?? color); } });
  return true;
}
