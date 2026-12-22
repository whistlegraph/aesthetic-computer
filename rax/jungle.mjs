// 🌴 The trail behind the palm stone. Both the room and the page use these
// positions. North is +z. The server moves the cats in jungle-run.mjs.
export const JUNGLE_ROOM = 'jungle';
export const isJungleRoom = room => room === JUNGLE_ROOM;
export const JUNGLE = Object.freeze({
  half: 72, trail: 6,
  thicket: Object.freeze({ deep: 1.3, tall: 3.4 }),
  reach: 1.34, // running pickup radius
  spacing: 2, bite: 1.46, shot: 22,
});
export const JUNGLE_CHEST = Object.freeze({ x: 0, y: .3, z: 63.6, reach: 3.1 });

// A coin sits halfway across a tread, never on the seam between two.
// Shots, paws and feet all meet the same 30 cm stone steps.
const ridges = [
  {start:-35, end:-13, steps:8},
  {start:-9, end:22, steps:11},
  {start:26, end:55, steps:12},
];
export function trailY(z) {
  const tread=Math.round(z);
  for (const {start,end,steps} of ridges) {
    if (tread>=start && tread<=end) return .3*Math.min(steps,tread-start+1,end-tread+1);
  }
  return 0;
}

// Turn across the ridges and back into the hollows. Keep the first
// encounter in sight from the window and the last few coins on the flat.
const bends = [
  [-60,0],[-52,0],[-43,2.5],[-36,-.9],[-29,-3.05],[-21,2.95],
  [-15,.4],[-9,-2.9],[-2,2.65],[5,-2.8],[13,3.05],[20,-1.2],
  [26,-3],[33,2.85],[40,-2.8],[48,2.95],[55,-1.8],[60,0],
];
export function trailX(z) {
  if (z<=bends[0][0]) return 0;
  for (let i=1;i<bends.length;i++) {
    const [end,x]=bends[i];
    if (z>end) continue;
    const [start,from]=bends[i-1], t=(z-start)/(end-start);
    return from+(x-from)*t*t*(3-2*t);
  }
  return 0;
}
export const JUNGLE_COINS = Object.freeze(Array.from({ length: 60 }, (_, i) => {
  const z = -60 + JUNGLE.spacing*i;
  return Object.freeze({ x: trailX(z), y: trailY(z)+.76, z });
}));
export const hasCoin = (run, i) => !!(run?.taken?.[i >>> 5] & (1 << (i & 31)));

// A panther springs from the side and closes faster than a tiger.
export const JUNGLE_DENS = Object.freeze([
  ['tiger', -1.35, -37], ['panther', 3.1, -19], ['tiger', -2.6, -2],
  ['tiger', 2.3, 14], ['panther', -3.2, 29], ['tiger', 2.7, 43],
  ['panther', -1.6, 56],
].map(([kind,x,z]) => Object.freeze({kind,x,z})));
export const jungleComplete = (gold,cleared) => gold===JUNGLE_COINS.length && cleared===JUNGLE_DENS.length;
export const isCat = kind => kind === 'tiger' || kind === 'panther';

// Count each player's own gold and the whole party's hunt. Looking back
// from the ruins, point out the closest missing coin along the trail.
export function jungleProgress(run,body,ammo,actors=[]) {
  const {gold,cleared=0,bitten,opened}=run;
  const ready=jungleComplete(gold,cleared);
  const distance=Math.hypot(body.x-JUNGLE_CHEST.x,body.z-JUNGLE_CHEST.z);
  const locked=!opened && !ready && distance<JUNGLE_CHEST.reach+1.5;
  const icon=bitten || (opened ? 'medallion' : locked ? 'lock' : 'chest');
  const status=bitten ? 'bite' : opened ? 'won' : locked ? 'locked' : Math.ceil(distance)+'m';
  let hint='';
  if (opened) hint='exit behind chest';
  else if (!bitten) {
    const missed=gold<JUNGLE_COINS.length && JUNGLE_COINS.findLast((p,i)=>p.z<body.z-1.7 && !hasCoin(run,i));
    if (missed) hint='coin '+Math.ceil(Math.hypot(body.x-missed.x,body.z-missed.z))+'m back';
    else if (ready) hint='reach the chest';
    else if (ammo===0) hint=gold===JUNGLE_COINS.length ? 'reloading' : 'coins reload';
    else if (locked && gold<JUNGLE_COINS.length) hint='collect every coin';
    else if (locked) {
      let nearest=Infinity;
      for (const [,x,,z,,kind] of actors)
        if (isCat(kind) && z<body.z-1.7) nearest=Math.min(nearest,Math.hypot(body.x-x,body.z-z));
      hint=nearest<Infinity ? 'cat '+Math.ceil(nearest)+'m back' : 'defeat every cat';
    }
    else if (body.z< -55) hint='coins reload   one bite kills';
  }
  return {coins:gold+'/'+JUNGLE_COINS.length,cats:cleared+'/'+JUNGLE_DENS.length,
    ready,locked,icon,status,hint};
}

// Body and head together, with the long axis turning with the cat. The
// page uses the same bounds for the sights as the server does for shot.
export function catBox({x,y,z,yaw}) {
  const a = yaw * Math.PI / 180, s = Math.abs(Math.sin(a)), c = Math.abs(Math.cos(a));
  const w = .5*c + 1.03*s, d = .5*s + 1.03*c;
  return {xMin:x-w,xMax:x+w,yMin:y-.83,yMax:y+.61,zMin:z-d,zMax:z+d};
}

// A mossy stone set into the south thicket carries the window home.
export const JUNGLE_DOOR = Object.freeze({x:0,z:-69.4});

// 🕳️ The hole behind the ruin: the way home after opening the chest.
export const JUNGLE_HOLE = Object.freeze({ x: 0, z: 68.2, r: 1.3 });
export const inHole = (p) => !!p && Math.hypot(p.x - JUNGLE_HOLE.x, p.z - JUNGLE_HOLE.z) < JUNGLE_HOLE.r - 0.25;

// 🧍 Bodies arrive in rows north of the window, facing north into the clearing.
export const jungleSpawn = (seat) => ({
  x: (seat % 2 ? 1 : -1) * (0.7 + Math.floor((seat % 8) / 2) * 1.2),
  z: -66 + Math.floor(seat / 8) * 1.1, yaw: 0,
});

// A shotgun loan belongs to a seat for the duration of one run.
export const jungleGun = seat => 'house-jungle-shotgun-' + seat;

const hash2 = (x, y, seed = 0) => {
  let n = Math.imul(x | 0, 374761393) ^ Math.imul(y | 0, 668265263) ^ Math.imul(seed | 0, 2147483647);
  n = Math.imul(n ^ (n >>> 13), 1274126177);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
};

// 🏛️ The ruin at the north end: a dais, and pillars round it, some of them broken.
const RUIN = Object.freeze({ x: 0, z: 63, wide: 8, deep: 7, rise: JUNGLE_CHEST.y });
const PILLARS = Object.freeze([[-3.3, 60, 3.6], [3.3, 60, 3.6], [-3, 65, 2.2], [3, 65, 3.6], [-4.6, 62, 0.9], [4.6, 62, 2.9]]
  .map(([x, z, tall]) => Object.freeze({ x, z, tall, r: 0.34 })));
// Leave the inside of every bend clear for a runner following the coins.
const STONES = Object.freeze([[-3,-56], [-3,-44], [3.5,-32], [-3.4,-25], [-3.4,-14], [3.1,-7],
  [3.4,6], [3.5,19], [3.1,25], [-3.4,33], [3.55,39], [-3.5,49], [3.6,55]]
  .map(([x,z],i) => Object.freeze({x,z,w:1.4+.25*(i%3),h:.9+.24*(i%4),d:1.2})));
const POSTS = Object.freeze([-51, -23, 8, 37, 53].flatMap(z =>
  [-1, 1].map(side => Object.freeze({ x: side * 5.2, z, tall: 3.6, r: .3 }))));

// 🌳 The trees: down both sides of the trail, each shaken, some missing, and
// none on the ruin. The same every time, on the server and the page.
let grove = null;
export function jungleTrees() {
  if (grove) return grove;
  const list = [];
  for (let j = 0; j < 36; j++) for (const side of [-1, 1]) {
    if (hash2(j, side, 21) < 0.2) continue;
    const x = side * (4.1 + 1.2 * hash2(j, side, 22)), z = -62 + j * 3.6 + (hash2(j, side, 23) - 0.5) * 2;
    if (JUNGLE_DENS.some(d => Math.hypot(x-d.x, z-d.z) < 1.6)) continue;
    if (z > RUIN.z - RUIN.deep / 2 - 2) continue;
    if (STONES.some((s) => Math.hypot(s.x - x, s.z - z) < 1.8) || POSTS.some((q) => Math.hypot(q.x - x, q.z - z) < 1.4)) continue;
    list.push(Object.freeze({ x, z, r: 0.24 + 0.2 * hash2(j, side, 24), tall: 5 + 3.5 * hash2(j, side, 25), seed: list.length }));
  }
  return (grove = Object.freeze(list));
}

const box = (xMin, xMax, yMin, yMax, zMin, zMax, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, ...extra });
// 🧱 What a body meets here besides the room's block (world.mjs roofBoxes puts
// the block under these): the thicket round the edge, so nobody walks off it;
// the trunks; the stones; the ruin's dais (stood on) and pillars; the window stone.
let solids = null;
export function jungleBoxes() {
  if (solids) return solids;
  const { half: h, thicket: T } = JUNGLE, list = [];
  const W = JUNGLE.trail;
  list.push(box(-h, h, 0, T.tall, h - T.deep, h, { jungle: 'thicket' }), box(-h, h, 0, T.tall, -h, -h + T.deep, { jungle: 'thicket' }));
  const canopy=T.tall+Math.max(...ridges.map(r=>.3*r.steps));
  list.push(box(W, h, 0, canopy, -h, h, { jungle: 'thicket' }), box(-h, -W, 0, canopy, -h, h, { jungle: 'thicket' }));
  for (const {start,end} of ridges) for (let z=start;z<=end;z++)
    list.push(box(-W,W,0,trailY(z),z-.5,z+.5,{jungle:'terrace',stair:true}));
  for (const q of POSTS) list.push(box(q.x - q.r, q.x + q.r, 0, q.tall+trailY(q.z), q.z - q.r, q.z + q.r, { jungle: 'post' }));
  for (const t of jungleTrees()) list.push(box(t.x - t.r, t.x + t.r, 0, t.tall+trailY(t.z), t.z - t.r, t.z + t.r, { jungle: 'trunk' }));
  for (const s of STONES) list.push(box(s.x - s.w / 2, s.x + s.w / 2, 0, s.h+trailY(s.z), s.z - s.d / 2, s.z + s.d / 2, { jungle: 'stone' }));
  list.push(box(RUIN.x - RUIN.wide / 2, RUIN.x + RUIN.wide / 2, 0, RUIN.rise, RUIN.z - RUIN.deep / 2, RUIN.z + RUIN.deep / 2, { stair: true, jungle: 'dais' }));
  for (const p of PILLARS) list.push(box(p.x - p.r, p.x + p.r, 0, p.tall, p.z - p.r, p.z + p.r, { jungle: 'pillar' }));
  list.push(box(-1.16, 1.16, RUIN.rise, RUIN.rise+1.32, JUNGLE_CHEST.z-.66, JUNGLE_CHEST.z+.66, { jungle: 'chest' }));
  list.push(box(-1.5,1.5,0,3,JUNGLE_DOOR.z-1.47,JUNGLE_DOOR.z-.07,{jungle:'window'}));
  return (solids = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The drawing (view.mjs). Flat colours, a shade to a face, as the rest of rax.
const STONE = 0x8c8a7a, STONE_DARK = 0x626052, STONE_TOP = 0xa3a08c, MOSS = 0x5f7d3f, MOSS_DARK = 0x45602c;
const BARK = 0x5c3f28, BARK_DARK = 0x3f2a1a, VINE = 0x4f8f2e, EARTH = 0x4a3a26, EARTH_DARK = 0x33271a, PATH = 0x96743e;
const GRASS = [0x2f7633, 0x34853c, 0x277041, 0x3d8f3e, 0x327a48];
const LEAVES = [[0x1f5a2a, 0x17431f, 0x2c7a36], [0x27682f, 0x1b4a22, 0x39903f], [0x1b5230, 0x133b22, 0x2a7444]];
const POOL_GLOW = 0x58d6e6;

function paintWindowStone({box}) {
  const {x,z}=JUNGLE_DOOR;
  for (let i=0;i<4;i++) {
    const w=i===3 ? 2.65 : 3;
    box(x,.375+i*.75,z-.77,w,.75,1.4,STONE,STONE_DARK,i===3 ? MOSS : STONE_TOP);
    box(x,.73+i*.75,z-.065,w,.04,.016,i===3 ? MOSS : STONE_DARK);
  }
  for (let i=0;i<12;i++) {
    const u=(i-5.5)*.218, h=.13+hash2(i,3,31)*(.15+Math.abs(u)*.55);
    box(x+u,3.04-h/2,z-.04,.18,h,.09,i%2 ? VINE : MOSS,MOSS_DARK,MOSS);
  }
}
// A folded leaf in two shades. High fronds arch over the trail, ground
// leaves curl up out of the shade. Use faces alone for the thin blades.
function frond({quad}, x,y,z, a,length,rise,bend,width, palette) {
  const s=Math.sin(a), c=Math.cos(a);
  const at=(t,side=0) => [
    x + length*t*s + side*width*c,
    y + t*rise + 4*t*(1-t)*bend - Math.abs(side)*width*.48,
    z + length*t*c - side*width*s,
  ];
  const [shade,leaf,tip]=palette, base=at(0), ridge=at(.44), end=at(1);
  quad(base,at(.47,1),end,ridge,[shade,leaf,tip,tip]);
  quad(ridge,end,at(.47,-1),base,[leaf,tip,shade,shade]);
}

const FRONDS = [
  [0x163f36,0x16734e,0x53cd65], [0x15502e,0x469f32,0xabdc35],
  [0x093e39,0x16846a,0x25d698], [0x14331e,0x388742,0x78cc3f],
];

function undergrowth(mesh) {
  const {box,quad}=mesh;
  for (const side of [-1,1]) for (let k=0;k<37;k++) {
    const seed = (n) => hash2(k,side,90+n);
    const x=side*(5.46+.36*seed(0)), z=-67+k*3.8+seed(1);
    const tall=.66+1.32*seed(2), base=trailY(z);
    for(let j=0;j<7;j++) {
      const a=-side*(.16+j*.46);
      frond(mesh,x,base+.04,z,a,1.1+seed(3+j),tall*(.47+seed(10+j)),.48,.33,FRONDS[(k+j)%4]);
    }
    // Clusters of bromeliads along the tops of the banks.
    for(let j=0;j<5;j++) {
      const a = -side*(.31+j*.62);
      frond(mesh,side*5.93,base+3.9,z,a,1.44+seed(18+j),-1.42*seed(24+j),.94,.55,FRONDS[(j+k)%4]);
    }
    if (k%2===0) {
      const hue=k%4 ? 0xff3c67 : 0xff902e;
      for (let j=0;j<3;j++) {
        const px=x-side*.56, pz=z+(j-1)*.43, h=tall+.12+.14*j;
        for (let i=0;i<4;i++) {
          const u=.2*side*(i%2 ? -1 : 1), y=base+h+i*.17;
          quad([px,y-.21,pz-.083],[px+u,y+.12,pz-.09],[px+u,y+.24,pz+.12],
            [px,y-.08,pz+.08],[0xc61a35,hue,0xffeb5e,hue]);
        }
        box(px,base+h*.5,pz,.052,h,.052,0x6aab26,MOSS_DARK,VINE);
      }
    }
  }
}

// 🌴 The clearing: its earth and grass, the way in, the thicket, the trees, the stones, the ruin and the window home.
export function paintJungle(mesh) {
  const { box: draw, quad } = mesh, { half: h, thicket: T } = JUNGLE;
  draw(0, -1.6, 0, 2 * h, 3, 2 * h, EARTH, EARTH_DARK, EARTH); // (the block of earth it all stands on, in place of a roof's slab)
  const W=JUNGLE.trail;
  // The worn path snakes across each stone, with a darker riser where
  // the next step begins. Both sides of a ridge are walkable.
  for (let z=-h;z<=h;z++) {
    const y=trailY(z), a=Math.max(-h,z-.5), b=Math.min(h,z+.5);
    for (let x=-W-2;x<W+2;x+=2) {
      const color=GRASS[Math.floor(hash2(x,z,1)*GRASS.length)];
      quad([x,y+.01,a],[x,y+.01,b],[x+2,y+.01,b],[x+2,y+.01,a],color);
    }
    const edge=(side,t)=>[trailX(t)+side*(1.56+.33*hash2(2*t,side,1)),y+.018,t];
    if (!y) {
      quad(edge(-1,a),edge(-1,b),edge(1,b),edge(1,a),hash2(z,3,2)<.33 ? 0x90744c : PATH);
      for (const side of [-1,1]) {
        const c=hash2(z,side,3)<.5 ? 0xaba258 : 0x7d8b39;
        draw(edge(side,z)[0],.027,z,.35+.4*hash2(z,side,4),.012,.6,c,c,c);
      }
      continue;
    }
    const stone=z< -10 ? 0xc69759 : z<24 ? 0xae7354 : 0x599486;
    for (const side of [-1,1]) {
      const t=z+side*.5, below=trailY(z+side);
      if (below<y) {
        quad([-W,below,t],[-W,y+.01,t],[W,y+.01,t],[W,below,t],[EARTH_DARK,MOSS,MOSS,EARTH_DARK]);
        draw(trailX(t),y-.135,t,3.36,.30,.025,STONE_DARK,EARTH_DARK,STONE_TOP);
      }
    }
    const strip=(u,v,color)=>quad(edge(u,a),edge(u,b),edge(v,b),edge(v,a),color);
    strip(-1,1,STONE_DARK);
    // Offset the seams, a band of jade and a brass stud along each side.
    const at=(s,t)=>[edge(s,t)[0],y+.028,t];
    const tile=(u,v,color)=>quad(at(u,a+.025),at(u,b-.025),at(v,b-.025),at(v,a+.025),color);
    const seam=z%2 ? -.26 : .26;
    tile(-.87,seam-.014,stone);
    tile(seam+.014,.87,stone);
    for (const side of [-1,1]) {
      tile(side*.90,side*.985,0x17665e);
      if (!(z%2)) draw(at(side*.94,z)[0],y+.04,z,.115,.035,.17,0xca7222,0x8e470e,0xffcb51);
    }
  }
  undergrowth(mesh);
  // Broad leaves and small heliconias at the forest edge.
  for (let k = 0; k < 330; k++) {
    const x = (hash2(k, 1, 41) - 0.5) * (2 * W - 1), z = (hash2(k, 2, 41) - 0.5) * (2 * h - 4);
    if (Math.abs(x-trailX(z)) < 2.1 || Math.abs(x)<1.7 || z>59) continue;
    const base=trailY(z), tall = .38+.64*hash2(k,3,41), leaf = LEAVES[k % 3];
    for (let j=0;j<5;j++) {
      const a = j*2.4 + k, dx = Math.sin(a)*tall, dz = Math.cos(a)*tall;
      const rise=tall*(.52+j*.11), y=base+rise;
      quad([x,base,z], [x+dx*.5+dz*.17,base+rise*.76,z+dz*.5-dx*.17], [x+dx,y,z+dz],
        [x+dx*.5-dz*.17,base+rise*.72,z+dz*.5+dx*.17], j%2 ? leaf[2] : 0x63ac41);
    }
    if (k%4 === 0) {
      draw(x,base+tall*.55,z,.065,tall*1.1,.065,VINE,MOSS_DARK,VINE);
      for(let j=0;j<3;j++) draw(x+(j%2-.5)*.1,base+tall+.1*j,z,.16,.12,.13,j===2 ? 0xffbd30 : 0xff5540,0xd5343b,0xff9242);
    }
  }
  // The thicket, with a second row of crowns behind it.
  for (let k = -h; k < h; k += 2) for (const side of [1, -1]) {
    const tall = trailY(k+1) + T.tall + 1.6 * hash2(k, side, 51), leaf = LEAVES[Math.floor(hash2(k, side, 52) * 3)];
    draw(side * (W + 1), tall / 2, k + 1, 2, tall, 2, ...leaf);
    draw(side * (W + 0.6), tall + 0.4, k + 1, 1.6, 1.1, 1.6, leaf[2], leaf[0], leaf[2]);
    const far = LEAVES[Math.floor(hash2(k, side, 53) * 3)], back = trailY(k+1) + T.tall + 2.5 + 3 * hash2(k, side, 54);
    draw(side * (W + 4), back / 2, k + 1, 4, back, 2, far[1], far[1], far[0]);
  }
  for (let k = -W; k < W; k += 2) for (const side of [1, -1]) {
    const tall = T.tall + 1.6 * hash2(k, side, 55), leaf = LEAVES[Math.floor(hash2(k, side, 56) * 3)];
    draw(k + 1, tall / 2, side * (h - T.deep / 2), 2, tall, T.deep, ...leaf);
  }
  for (const q of POSTS) {
    const top=q.tall+trailY(q.z);
    draw(q.x,top/2,q.z,2*q.r,top,2*q.r,STONE,STONE_DARK,MOSS);
    draw(q.x,top+.12,q.z,2*q.r+.2,.24,2*q.r+.2,STONE_TOP,STONE_DARK,MOSS);
    if (q.x<0) for (let k=-5; k<5; k++) {
      const sag = .8*(1-Math.abs(k+.5)/5.5);
      draw(k+.5,top-sag,q.z,1.02,.08,.08,VINE,MOSS_DARK,VINE);
    }
  }
  for (const t of jungleTrees()) {
    const top=t.tall+trailY(t.z), leaf = LEAVES[t.seed % 3], wide = 2 * t.r;
    draw(t.x, top / 2, t.z, wide, top, wide, BARK, BARK_DARK, BARK);
    draw(t.x, trailY(t.z)+0.2, t.z, wide + 0.4, 0.4, wide + 0.4, BARK_DARK, BARK_DARK, BARK); // (its foot)
    // A crown in three tiers, each turned off the last by its own shake.
    for (let k = 0; k < 3; k++) {
      const span = (5.5 - k * 1.2) * (0.8 + 0.5 * hash2(t.seed, k, 61));
      const ox = (hash2(t.seed, k, 62) - 0.5) * 1.2, oz = (hash2(t.seed, k, 63) - 0.5) * 1.2;
      draw(t.x + ox, top - 0.6 + k * 0.9, t.z + oz, span, 1.0, span, ...leaf);
    }
    // Palm sprays below the square crown silhouette.
    for (let i=0;i<8;i++) {
      const a = i*Math.PI/4+t.seed*.72;
      frond(mesh,t.x,top-1.5,t.z,a,3.4+hash2(t.seed,i,73),-1.2-hash2(t.seed,i,71),.94,.62,FRONDS[(i+t.seed)%4]);
    }
    // Vines let down from the crown.
    for (let k = 0; k < 3; k++) {
      const a = hash2(t.seed, k, 64) * Math.PI * 2, far = 0.9 + 0.7 * hash2(t.seed, k, 65), long = 1.2 + 2.4 * hash2(t.seed, k, 66);
      const x=t.x+Math.cos(a)*far, z=t.z+Math.sin(a)*far;
      draw(x,top-.9-long/2,z,.06,long,.06,VINE,MOSS_DARK,VINE);
      for (let i=0;i<4;i++) frond(mesh,x,top-1-long+i*.35,z,a+i*Math.PI,.36,-.29,.12,.19,FRONDS[i]);
    }
  }
  for (const s of STONES) {
    const height=s.h+trailY(s.z);
    draw(s.x, height / 2, s.z, s.w, height, s.d, STONE, STONE_DARK, MOSS);
    draw(s.x + s.w * 0.3, trailY(s.z)+s.h * 0.3, s.z + s.d * 0.45, s.w * 0.5, s.h * 0.6, 0.2, STONE_DARK, STONE_DARK, STONE_TOP);
  }
  draw(RUIN.x, RUIN.rise / 2, RUIN.z, RUIN.wide, RUIN.rise, RUIN.deep, STONE, STONE_DARK, STONE_TOP);
  draw(RUIN.x, RUIN.rise + 0.02, RUIN.z, RUIN.wide * 0.5, 0.04, RUIN.deep * 0.5, MOSS, MOSS_DARK, MOSS);
  // The sun on the pendant repeats on the paving and in the gold bands.
  const gilt=0xffc02a, trim=0xab590c, shine=0xffec74, teal=0x147f75;
  for (const side of [-1,1]) {
    draw(side*2.24,.32,RUIN.z,.23,.046,6.68,teal,STONE_DARK,teal);
    for(const x of [1.99,2.5]) draw(side*x,.32,RUIN.z,.094,.047,6.73,trim,STONE_DARK,gilt);
    for(let k=0;k<9;k++) draw(side*2.24,.35,60.1+k*.72,.14,.03,.24,trim,trim,shine);
  }
  for (let i=0;i<12;i++) {
    const a=i*Math.PI/6, r=i%3===0 ? 1.04:.7;
    const at = (a,r) => [r*Math.sin(a),.35,61.06+r*Math.cos(a)];
    mesh.tri(at(a-.26,.32),at(a,r),at(a+.26,.32),gilt);
    mesh.tri(at(a,.35),at(a+.53,.35),at(a,0),teal);
  }
  for (const p of PILLARS) {
    draw(p.x, p.tall / 2, p.z, 2 * p.r, p.tall, 2 * p.r, STONE, STONE_DARK, p.tall < 3 ? MOSS : STONE_TOP);
    draw(p.x,.26,p.z,.97,.49,.97,STONE_DARK,STONE_DARK,STONE);
    for(const y of [.6,p.tall-.19]) {
      draw(p.x,y,p.z,.79,.27,.79,teal,0x074940,teal);
      for(const dy of [-.16,.16]) draw(p.x,y+dy,p.z,.81,.067,.81,gilt,trim,shine);
      draw(p.x,y,p.z-.41,.125,.125,.064,shine,gilt,gilt);
    }
    if(p.tall>2) {
      for(const side of [-1,1]) {
        draw(p.x+side*.253,p.tall*.5+.1,p.z-.353,.048,p.tall-1.09,.042,STONE_DARK,MOSS_DARK,STONE_TOP);
      }
      for (let k=0;k<6;k++) {
        const a=k*1.04;
        frond(mesh,p.x,p.tall+.17,p.z,a,1.22,-.7+.32*Math.sin(a),.27,.33,FRONDS[k%4]);
      }
    }
    if (p.tall >= 3) draw(p.x, p.tall + 0.1, p.z, 2 * p.r + 0.3, 0.2, 2 * p.r + 0.3, STONE_TOP, STONE_DARK, MOSS);
  }
  paintWindowStone(mesh);
  // The hole's kerb, behind the ruin.
  for (let k = 0; k < 10; k++) {
    const a = (k / 10) * Math.PI * 2;
    draw(JUNGLE_HOLE.x + Math.cos(a) * (JUNGLE_HOLE.r + 0.2), 0.12, JUNGLE_HOLE.z + Math.sin(a) * (JUNGLE_HOLE.r + 0.2), 0.6, 0.24, 0.6, k % 3 ? STONE : STONE_DARK, STONE_DARK, k % 2 ? MOSS : STONE_TOP);
  }
}

// 🕳️ The hole, shut (a slab over it) and open (dark, with the pool's light at the bottom of it).
export function paintHole(open) {
  return ({ box: draw }) => {
    const { x, z, r } = JUNGLE_HOLE;
    if (!open) { draw(x, 0.1, z, 2 * r, 0.2, 2 * r, STONE, STONE_DARK, STONE_TOP); draw(x, 0.21, z, r, 0.03, r, MOSS, MOSS_DARK, MOSS); return; }
    draw(x, 0.02, z, 2 * r, 0.03, 2 * r, 0x06100c, 0x06100c, 0x06100c);
    draw(x, 0.04, z, r, 0.03, r, POOL_GLOW, POOL_GLOW, POOL_GLOW);
  };
}
