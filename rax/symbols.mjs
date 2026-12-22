// ✳️ rax's own symbols: small marks drawn by hand, eight squares a side, for
// what the screen says in a picture (a goal's word, a boss's name, the
// battery, the country a room is kept in). They are rax's, not a font's and
// not the emoji set's (2026-11-28, @jeffrey: "id prefer my own custom symbols
// over emoji for rax"). Rows from the top; a letter is an ink:
//   #  the symbol's own colour, handed in where it is drawn
//   o  white     k  dark     r  red     b  blue     y  yellow     g  grey
// Add one by drawing it here. Nothing else needs to know its name.
export const AXIS = { x: 0xff6b6b, y: 0x6fdc6f, z: 0x6aa8ff };
export const SYMBOL_INKS = { o: 0xffffff, k: 0x10131c, r: 0xff5a5f, b: 0x3b6cff, y: 0xffe066, g: 0x8b90a0, w: 0x966034, p: 0xff78c8, c: 0x41f8f9, t: 0x287592, a: 0xf2a34c, m: 0xc34e77, n: 0x343451, l: 0xafeee4, v: 0x9146ff }; // (w: a shotgun's wood; p: an SMG's stripe)
export const SYMBOLS = {
  sabers: [
    'oo........oo',
    '.op......co.',
    '..op....co..',
    '...op..co...',
    '....opco....',
    '.....oo.....',
    '..y.coop.y..',
    '..yy....yy..',
    '..pyy..yyc..',
    '.p..y..y..c.',
    'yy........yy',
  ],
  steam: [
    '......#######......',
    '....###########....',
    '...########ooo##...',
    '..########ooooo##..',
    '.########oo###oo##.',
    '.########o#####o##.',
    '#########o#####o###',
    '#########o#####o###',
    '########ooo###oo###',
    'o#######ooooooo####',
    'ooo###ooooooo######',
    'oooooo##oooo#######',
    '##ooooo##o#########',
    '.###oooo#o########.',
    '.###o#oo#o########.',
    '..###o##o########..',
    '...###oo########...',
    '....###########....',
    '......#######......',
  ],
  youtube: ['..........','..........','.rrrrrrrr.','rrrrorrrrr','rrrroorrrr','rrrrooorrr','rrrroorrrr','.rrrorrrr.','..........','..........'],
  twitch: ['.vvvvvvvvv','vvooooooov','vvookokoov','vvookokoov','vvooooooov','vvoooooov.','vvvvvoov..','vvvvoov...','..vvov....','..vvv.....'],
  instagram: ['..pppppp..','.p......p.','p......o.p','p..oooo..p','m.o....o.m','m.o....o.m','r..oooo..r','r........r','.a......a.','..aaaaaa..'],
  tiktok: [
    '.....coo..',
    '.....coor.',
    '.....cooor',
    '.....co.ro',
    '..cc.cor.r',
    '.coo.cor..',
    'co.r.cor..',
    'co..coor..',
    '.ooooor...',
    '..rrrr....',
  ],
  // a gun, from its side: to be taken up
  gun: ['........', '#######g', '#######.', '.##k#...', '.##.....', '.##.....', '........', '........'],
  // 🔫 Each gun as its picture at the foot of the screen has it, small (2026-11-29, @jeffrey: "can the yellow icons be different per gun too … just like the side graphics"): the pistol's slide over a raked grip; the SMG's square body, a stub of barrel, its pink stripe and the long magazine under it; the shotgun's long barrel over its tube, the pump, and a wooden stock falling away behind.
  pistol: ['.........', '########g', '########.', '.##.k#...', '.##......', '##.......', '##.......', '........'],
  smg: ['..........', '########gg', '#pppppp#..', '########..', '.##...##..', '.##...##..', '......##..', '......##..'],
  rocket: ['..ooooo.....', '.okkkkkoorr.', 'rocckccocrrk', '.okkkkkoorr.', '..nnnnnng...', '..##..gg....', '.##.........', '............'],
  railgun: ['............', 'gg######gggg', '##cccccccccc', '..######gggg', '..##........', '.##.........', '............', '............'],
  shotgun: ['............', 'ww########gg', 'www#######..', '.www..ww....', '..ww..ww....', '...w........', '............', '............'],
  campfire: ['....a....','..a.aa.a.','..aaaaaa.','..ayyyya.','.aykykyya','.ayyyayya','..aaaaaa.','wwwwwwwww','ooow.wwww'],
  butterfly: ['...yyy...', 'yy.yky.yy', 'y.yyyyy.y', 'y..y.y..y', '.yyy.yyy.', 'y..yyy..y', 'yyy#.#yyy', '...#.#...', '...###...'],
  soccer: ['...kkk...', '.ooogooo.', '.oogkgoo.', 'kogkkkgok', 'kogkkkgok', 'kookkkook', '.ogooogo.', '.kgooogk.', '...ggg...'],
  tiger: ['kk....kk','kakkkkak','.aakaak.','kaakaaak','kaykkyak','kaooooak','.okkkko.','..oooo..'],
  panther: ['nk....kn','knkkkknk','.knnnnk.','knkkkknk','kckkkkck','knnppnnk','.ngkkgn.','..knnk..'],
  coin: ['..yyyy..','.yoyyaa.','yoayyywa','yoyoyywa','yyyoyywa','ayyyyawa','.aaaaaw.','..wwww..'],
  chest: ['.yyyyyy.','yawwwway','ywaaaawy','kkkkkkkk','yyyooyyy','ywwyywwy','ywwwwwwy','ayyyyyya'],
  medallion: ['y......y','.a....a.','..yyyy..','.yoyyay.','.yaccay.','.yaccty.','.ayyaaa.','..aaaa..'],
  trophy: ['.yyyyyyy.', 'yyoyyygyy', 'y.yyyyg.y', 'yyoyyygyy', '..yyyyg..', '....y....', '...yyy...', '..yyyyy..'],
  // Twin rotors, camera light and landing feet, seen from the front.
  drone: ['##t...t##', '.t.....t.', '.ltt#ttt.', '..talltt.', '..natont.', '..nmmtn..', '.tt...tt.'],
  camera: ['.llt.llt.', '.tnt.tnt.', '#ttttt..l', '#ttaat.lt', 'tnnmatt#t', 'tnnmmn.nt', '.nnnnn...'],
  // a head, jaw open: what comes out of the tower
  robot: ['.#####.', '#o###o#', '.#####.', '.#...#.', '##...##'],
  soldier: ['..###.', '.#####', '..#o#.', '.####.', '#.##.#', '..#.#.'],
  zombie: ['.###..', '.o#o..', '..##..', '####.#', '..###.', '..#..#'],
  gnat: ['#...#', '.#.#.', '#####', '..#..', '.#.#.'],
  kite: ['..#..', '.###.', '#####', '.###.', '..#..', '...#.'],
  anvil: ['.#####', '#####.', '..##..', '.####.'],
  bell: ['..#..', '.###.', '.#.#.', '#####', '..#..'],
  bishop: ['..#..', '.#.#.', '.##..', '..#..', '.###.', '#####'],
  // 🌴 the jungle's (enemies.mjs JUNGLE_ENEMIES): a mosquito and its needle, a macaw with its wings up, a beetle and its horn, the idol's stone face
  // 🌴 the palm cut in the stone that opens the wall (jungle-door.mjs)
  palm: ['.##...##.', '#..#.#..#', '...###...', '.##.#.##.', '#...#...#', '....#....', '....#....', '...##....', '...###...'],
  mosquito: ['#...#', '.###.', '..#..', '.###.', '..#..', '..#..'],
  macaw: ['#.....#', '##.#.##', '.#####.', '..###..', '...#...', '..#.#..'],
  beetle: ['..#...', '..##..', '.####.', '######', '######', '#.##.#'],
  'moss-idol': ['.######.', '########', '#kk##kk#', '########', '###..###', '#k#kk#k#', '########', '.##..##.'],
  // ✏️ the drawn cast's (enemies.mjs DRAWN_ENEMIES): a grin and its teeth, a ghost with a hand out, a long dog on three legs under a hat, a box that is an eye, two bulbs under a flame, a head with ringed eyes, teeth and mushrooms
  skittlemouth: ['#......#', '##....##', '#y#yy#y#', '.######.', '.#y##y#.', '..####..'],
  'blue-muppet': ['.###....', '#o#o#...', '#####.#.', '#rr####.', '.###....', '.##.....', '##......'],
  'chili-dog': ['....rr...', '#########', '.#..#..#.', '.##.##.##'],
  'kissy-tic': ['#.#.#.#', '#######', '#ooooo#', '#obbko#', '#ooooo#', '#######', '.#.#.#.'],
  onion: ['..a.a..', '...a...', '.#####.', '#k#b#k#', '.#####.', '..rrr..', '.#####.', '#######', '.#####.'],
  fungushead: ['v..v..v.', '.######.', '#yk##ak#', '########', '#kk#####', '#oooooo#', '#okokok#', '.######.'],
  flower: ['....pp....', '.pppmmppp.', '.pm####mp.', 'pp#ok#ok#p', 'pm######mp', '.p#kkkk#p.', '.pp####pp.', '..pmccmp..', '.cc.cc.cc.', '...cccc...'],
  head: ['.######.', '########', '#ok##ok#', '########', '##kkkk##', '#okokok#', '.#kkkk#.', '..####..'],
  // a glass with its sand run half through: wait
  wait: ['########', '.#yyyy#.', '..#yy#..', '...##...', '...##...', '..#.y#..', '.#.yyy#.', '########'],
  // a skull: more than one ended by one shot
  skull: ['.######.', '########', '#kk##kk#', '#kk##kk#', '###kk###', '.######.', '.#k#k#k.', '.######.'],
  // a lock: signing in
  lock: ['..####..', '.#....#.', '.#....#.', '########', '###kk###', '###kk###', '########', '........'],
  // ᛒ the Bluetooth rune: the headphones hear the watch (phones.mjs phonesLink)
  bluetooth: ['..#...', '..##..', '#.#.#.', '.###..', '.###..', '#.#.#.', '..##..', '..#...'],
  // …and the same, cut through: the link is dropped (the watch shot down, or out past its reach)
  'bluetooth-lost': ['...g...r', '...gg.r.', '.g.g.r..', '..ggr...', '..grg...', '.grg.g..', '.r.gg...', 'r..g....'],
  // a plug and its two pins: the wire
  plug: ['..#..#..', '..#..#..', '.######.', '.######.', '.######.', '..####..', '...##...', '...##...'],
  // a pointer: click
  click: ['#.......', '##......', '###.....', '####....', '#####...', '###.....', '#.##....', '...##...'],
  // 🫳 a pat: a finger over the glass and on it, and a mouse with its button up and down (two pictures each, shown in turn beside the word)
  'pat-hand-0': ['...#....', '...#....', '...##...', '..####..', '.#####..', '.#####..', '..###...', '........'],
  'pat-hand-1': ['........', '.#.#.#..', '...#....', '...##...', '..####..', '.#####..', '.#####..', '..###...'],
  'pat-mouse-0': ['.######.', '#..#...#', '#..#...#', '########', '#......#', '#......#', '#......#', '.######.'],
  'pat-mouse-1': ['.######.', '####...#', '####...#', '########', '#......#', '#......#', '#......#', '.######.'],
  tv: ['..#...#..', '.#######.', '#klkkkkt#', '#lkkkkkt#', '#kkkkkkt#', '#kkkkkkt#', '#kkkkkkr#', '.#######.', '..#...#..'],
  // a controller, two grips and its buttons: one is plugged in
  pad: ['........', '.######.', '########', '#k#gg#r#', '########', '###..###', '##....##', '........'],
  // a tooth with two roots: Brass Molar
  tooth: ['.##..##.', '########', '########', '########', '.######.', '.##..##.', '.##..##.', '.#....#.'],
  // 🔋 a cell: its case with the corners taken off and its nub, seven rows from the top, as the digits beside it are, so it sits on their middle (its inside, six by five, is filled with its level where it is used) (2026-11-29, @jeffrey: "the battery up top should be more vertically centered")
  battery: ['.######..', '#......#.', '#......##', '#......##', '#......##', '#......#.', '.######..', '.........'],
  // ⚡ a bolt, drawn over the cell's level while it charges (the cell's inside, six by five, from its top left)
  charge: ['...##.', '..##..', '.####.', '..##..', '.##...'],
  // 🇺🇸 the flag of the country the room is kept in: seven stripes, red at the top and the foot, and a blue canton of four with three white stars, in the same seven rows as the digits beside it (2026-11-29, @jeffrey: "american flag … those elements could be nicer")
  us: ['bbbbrrrr', 'bobboooo', 'bbobrrrr', 'bobboooo', 'rrrrrrrr', 'oooooooo', 'rrrrrrrr', '........'],
};
// Each square of a symbol: f(column, row, ink) for every one that is drawn.
export function symbolSquares(name, color, f) {
  const rows = SYMBOLS[name];
  if (!Array.isArray(rows)) return false;
  rows.forEach((row, r) => { for (let c = 0; c < row.length; c++) { const ch = row[c]; if (ch !== '.') f(c, r, ch === '#' ? color : SYMBOL_INKS[ch] ?? color); } });
  return true;
}

// A contact keeps its silhouette when the map tints it as friendly or hostile.
export function mapIconSquares(name, ink, plot) {
  return symbolSquares(name,ink,(x,y,color)=>plot(x,y,color===SYMBOL_INKS.k || color===SYMBOL_INKS.n ? 0x4b4753 : color===SYMBOL_INKS.o ? 0xffeadc : ink));
}
