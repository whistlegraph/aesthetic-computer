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
const up = ['..#', '.###', '#####', '..#', '..#', '..#'];
const down = [...up].reverse();
const board = ['#...........#', '.###########', '..#r#....#r#'];
const poses = {
  'play here': [[0,5,leap], [2,0,pal], [14,2,[
    '#', '##', '####', '#####', '######', '#####', '####', '##', '#',
  ]]],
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

// Composite once, then batch adjacent pixels of each colour into a single face.
function sprite(layers) {
  const grid = Array.from({length:14}, () => Array(20).fill('.'));
  for (const [left,top,rows] of layers) rows.forEach((row,y) => {
    for (let x=0; x<row.length; x++) if (row[x] !== '.') grid[y+top][x+left] = row[x];
  });
  const runs = [];
  grid.forEach((row,y) => {
    for (let x=0; x<row.length;) {
      const start = x, key = row[x++];
      while (row[x] === key) x++;
      if (key !== '.') runs.push({x:start, y, w:x-start, color:ink[key]});
    }
  });
  return runs;
}
export const touchArt = new Map(Object.entries(poses).map(([name,layers]) => [name,sprite(layers)]));
