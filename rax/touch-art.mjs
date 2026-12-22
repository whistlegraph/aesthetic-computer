import { eyeRows, eyeInks } from './guest-eye.mjs';

// The Rax pal in a violet cap and red shirt. The play HUD and IO diagrams
// share the same poses, measured in whole sprite pixels.
const ink = { '#':0x221332, v:0x753acb, l:0xc397ff, p:0xff91ab, r:0xf63d46,
  c:0xc2c8df, w:0xffffff, b:0x30cfe6, y:0xffdb59 };
const pal = [
  '..####',
  '.#llvv#',
  '#lvvvvv##',
  '#ccwwww#',
  '#cw#w#w#',
  '#cpwwwp#',
  '.######',
];
const leap = [
  '#w#......#w#',
  '.#rr####rr#',
  '...#rrrr#',
  '..###rr##',
  '.##..####',
  '........##',
];
const brake = ['####','#rr#','#rr#','#rr#','#rr#','#rr#','#rr#','####'];
const platform = ['.##############','#bbbbbbbbbbbbbb#','.##############'];
const up = ['..#', '.###', '#####', '..#', '..#', '..#'];
const down = [...up].reverse();
const board = ['#...........#', '.###########', '..#r#....#r#'];
// An open hand, a sight and a board. Each active pose fits the same grid.
const hand = [
  '...##..##', '..#ww##ww###', '..#ww##ww#ww#', '###ww##ww#ww###',
  '#w#ww##ww#ww#w#', '#w#wwwwwwwww#w#', '#wwwwwwwwwwwww#', '.#wwwwwwwwwww#',
  '..#wwwwwwwww#', '...#ccwwwww#', '....#######', '....#rrrrr#', '....#######',
];
const sight = [
  '.....###', '...###w###', '..#ww#w#ww#', '.#w..###..w#', '.#w.......w#',
  '####..#..####', '#ww#.#r#.#ww#', '####..#..####', '.#w.......w#', '.#w..###..w#',
  '..#ww#w#ww#', '...###w###', '.....###',
];
const ride = ['#.............#', '#w###########w#', '.#wwwwwwwwwww#', '..###########', '...#v#...#v#', '...###...###'];
const bubble = dot => [
  '..###########', '.#wwwwwwwwwww#', '#wwwwwwwwwwwww#', '#wwDDwwDDwwDDw#', '#wwDDwwDDwwDDw#',
  '#wwwwwwwwwwwww#', '.#wwwwwwwwwww#', '..####ww#####', '.....#ww#', '.....#w#', '.....##',
].map(row => row.replaceAll('D', dot));
const poses = {
  talk: [[2,1,bubble('v')]],
  use: [[2,0,hand]],
  fire: [[3,0,sight]],
  ride: [[2,4,ride]],
  strike: [[2,0,[
    '.............###',
    '............#ww#',
    '...........#wb#',
    '..........#wb#',
    '.........#wb#',
    '...##...#wb#',
    '...#y###wb#',
    '....#yywb#',
    '....##yy#',
    '...#p##yy#',
    '..#p#..##y#',
    '.#y#.....##',
    '.##',
  ]]],
  hop: [[3,1,eyeRows]],
  'play here': [[0,5,leap], [2,0,pal], [14,2,[
    '#', '##', '####', '#####', '######', '#####', '####', '##', '#',
  ]]],
  brake: [[5,0,brake],[11,0,brake],[2,9,platform]],
  jump: [[1,5,leap], [3,0,pal], [14,1,up], [4,12,['.######','########']]],
  'jump off': [[8,5,leap], [10,0,pal], [0,0,['..#####','....###','...####','..##..#','.##','##']], [0,11,board]],
  ollie: [[2,6,[
    '...######..###',
    '##rr#rrr#rrrw#',
    '#w#.rrrrr#..##',
    '...###rr####',
    '..##....###',
  ]], [6,0,pal], [1,9,[
    '.................#',
    '................#',
    '#........#######',
    '.########...#r#',
    '...#r#',
  ]]],
  duck: [[2,1,down], [3,9,[
    '...#rrrrrr#',
    '..#rr##rrrr#',
    '.##r#w#r##w#',
    '#cc#######c#',
    '####...#####',
  ]], [7,3,pal]],
  focus: [[0,0,[
    '####............####',
    '#..................#',
    '#......######......#',
    '.....##wwbbww##',
    '....#wwb###bbww#',
    '...#wwbb#w##bbww#',
    '..#wwwb#####bbwww#',
    '...#wwbb####bbww#',
    '....#wwbb##bbww#',
    '.....##wwbbww##',
    '#......######......#',
    '#..................#',
    '####............####',
  ]]],
  drop: [[0,0,[
    '....##',
    '...#cc######',
    '..#ccccccccc#',
    '##cccc#######',
    'r#cc##ccc#',
    'r#cc#..##',
    '##c#',
    '..#...#######',
    '......#wwwyy#',
    '......#wyyyy#',
    '......#yyyyr#',
    '......#yyrrr#',
    '......#######',
  ]], [14,4,down]],
  back: [[1,1,[
    '....#....########',
    '...##....#lllllv#',
    '..###....#lllllv#',
    '.####....#lllllv#',
    '###########llclv#',
    '###########llclv#',
    '.####....#lllllv#',
    '..###....#llllvv#',
    '...##....#llvvvv#',
    '....#....#vvvvvv#',
    '.........########',
  ]]],
};
for (const zoom of ['1x', '2x']) {
  const digit = zoom === '1x' ? ['.#.', '##.', '.#.', '.#.', '###'] : ['###', '..#', '###', '#..', '###'];
  poses[zoom] = [[2,0,[
    '...########',
    '.##wwwwwwww##',
    '#wwwwwwwwwbbw#',
    '#wwwwwwwwwwbb#',
    '#wwwwwwwwwwbb#',
    '#wwwwwwwwwwbb#',
    '#wwwwwwwwwwbb#',
    '#wwwwwwwwwwbb#',
    '#wwbbbbbbbbb##',
    '.##bbbbbbbb###',
    '...########.###',
    '.............###',
    '..............###',
    '...............##',
  ]], [5,3,digit], [10,4,['#.#','.#.','#.#']]];
}

// The second drawing is the downstroke. Keep the idle silhouette legible
// until the finger lands, then change the pose as well as sinking the cap.
const tuck = [
  '#w#......#w#',
  '.#rr####rr#',
  '..##rrrr##',
  '.#cc####cc#',
  '.####..####',
];
const pressed = {
  talk: [[2,2,bubble('y')]],
  use: [[2,1,hand], [6,5,['..#','.###','##y##','.###','..#']]],
  fire: [[3,1,sight], [7,5,['..y','.yry','yrwry','.yry','..y']]],
  ride: [[2,7,ride],[7,0,up]],
  strike: [[0,1,[
    '..........#',
    '.....##....##',
    '.....#y#.....##',
    '......#y#......#',
    '......#y###########',
    '.....##ywwwwwwwwwww#',
    '.#####yybbbbbbbb###',
    '#ypppp#y########',
    '.######y#.......#',
    '.....#y#......##',
    '.....##....###',
  ]]],
  hop: [[3,0,eyeRows], [4,4,[
    'hyyyyyyyygg',
    'yykkkkkkkgg',
    'gkkkkkkkkkb',
    'bgaatttagbb',
  ]], [5,12,['k.......k','k.......k']]],
  'play here': [[2,6,tuck], [4,1,pal], [15,3,['#','##','####','#####','####','##','#']]],
  brake: [[5,3,brake],[11,3,brake],[2,11,platform],
    [0,7,['#...#','..#']],[15,7,['#...#','..#']]],
  jump: [[1,5,tuck], [3,0,pal], [14,0,up], [2,10,['#...........#','..#..#.#..#','.#........#','....####']]],
  'jump off': [[8,5,tuck], [10,0,pal], [2,0,['...####','....###','...####','..##..#','.##','##']], [0,11,board],
    [14,10,['..##','##','...##']]],
  duck: [[2,4,down], [2,10,[
    '....##########',
    '..##rrrrrr##rr##',
    '.#cc#######w##cc#',
    '.################',
  ]], [8,5,pal]],
  ollie: [[3,5,tuck], [5,0,pal], [0,6,[
    '...................#',
    '.................##',
    '...............###r#',
    '.............##..##',
    '...........##',
    '#........##',
    '.########',
    '...#r#',
  ]]],
  focus: [[1,1,[
    '####..........####',
    '#................#',
    '#................#',
    '.....#......#',
    '...#.########.#',
    '..##############',
    '...##bbbbbbbb##',
    '.....########',
    '#................#',
    '#................#',
    '####..........####',
  ]]],
  drop: [[0,0,[
    '....##',
    '...#cc#########',
    '..#ccccccccccc#',
    '##cccc########',
    'r#ccc#',
    'r#cc#',
    '####',
  ]], [6,8,['#######','#wwwyy#','#wyyyy#','#yyyyr#','#yyrrr#','#######']], [14,7,down]],
  back: [[0,1,[
    '....#......########',
    '...##......#wwwwvv#',
    '..###......#wwwlvv#',
    '.####......#wwllvv#',
    '#########..#wwllvv#',
    '#########..#wwlcvv#',
    '.####......#wwllvv#',
    '..###......#wwllvv#',
    '...##......#wwwlvv#',
    '....#......#wwwwvv#',
    '...........########',
  ]]],
};
for (const zoom of ['1x','2x']) {
  const shift = zoom === '1x' ? -2 : 1;
  pressed[zoom] = poses[zoom].map(([x,y,rows]) => [x+shift,y,rows]);
  pressed[zoom].push([shift < 0 ? 15 : 0,0,['.#.','###','.#.']]);
}

// Composite once, then batch adjacent pixels of each colour into a single face.
function sprite(layers, palette) {
  const grid = Array.from({length:14}, () => Array(20).fill('.'));
  for (const [left,top,rows] of layers) rows.forEach((row,y) => {
    for (let x=0; x<row.length; x++) if (row[x] !== '.') grid[y+top][x+left] = row[x];
  });
  const runs = [];
  grid.forEach((row,y) => {
    for (let x=0; x<row.length;) {
      const start = x, key = row[x++];
      while (row[x] === key) x++;
      if (key !== '.') runs.push({x:start, y, w:x-start, color:palette[key]});
    }
  });
  return runs;
}
const drawings = source => new Map(Object.entries(source).map(([name,layers]) => [name,sprite(layers,name === 'hop' ? eyeInks : ink)]));
export const touchArt = drawings(poses);
export const pressedArt = drawings(pressed);
