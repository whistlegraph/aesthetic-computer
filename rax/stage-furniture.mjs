import { WALK } from './bowl-walk.mjs';
import { TRAINING } from './drone-training.mjs';
import { TOWER_TRAMPOLINE, TRAMPOLINE_STEPS, TRAMPOLINE_POSTS } from './trampoline.mjs';
// Stage furniture is built from the same local boxes for rendering and collision.
export const STAGE_RACK = Object.freeze({ z: -8, height: 0.92, spacing: 1.65 });
// Just west of the centreline between the rack and balloon dispenser.
export const STAGE_FLAG = Object.freeze({ x: -.75, z: 0, height: 4.6, radius: .065 });
export function buildFlagMast(box) {
  const {height, radius} = STAGE_FLAG;
  box(0, height / 2, 0, radius * 2, height, radius * 2, 0xb1bdc8, 0x7a8899, 0xe2e6ed);
  box(0, .06, 0, .30, .12, .30, 0x586878, 0x455562, 0x8492a2);
  box(0, height, 0, .17, .14, .17, 0xe7bd72, 0xb5884d, 0xffdf8c);
}
export const CLEAN_PAD = Object.freeze({ x: -7.2, z: 4.6, width: 1.8, depth: 1.4, height: .38 });
export function buildCleanPad(box) {
  const { width, depth, height } = CLEAN_PAD;
  box(0, .1, 0, width, .2, depth, 0x365b64, 0x284953, 0x456e75);
  box(0, (.2 + height) / 2, 0, width - .12, height - .2, depth - .12, 0x64dac0, 0x338c88, 0x4ab3a7);
}
export const STAGE_CLOUD_TOP = -22, STAGE_CLOUD_BOTTOM = -34;

// Both front panels meet a standing player's level sightline on the flat court.
const standingScreenY = 1.7;
// Face on the south side of the pedestal, in world metres.
export const SCHEME_SWITCH = Object.freeze({ x: -5.5, y: standingScreenY, z: -3.5, face: .20, reach: 2.5 });
// At the south rail, beside the wing pad, facing into the bowl.
export const WAVE_BUTTON = Object.freeze({ ...SCHEME_SWITCH, x: -2, y: WALK.y + standingScreenY, z: .65 - WALK.railAt, face: .322 });
const raisedSwitch = Object.freeze({ ...SCHEME_SWITCH, y: SCHEME_SWITCH.y + TOWER_TRAMPOLINE.height });
export const schemeSwitchFor = (mode, bare = false) => bare ? WAVE_BUTTON : mode === 'tower-trampoline' ? raisedSwitch : SCHEME_SWITCH;
export function buildSchemeSwitch(box, panel = SCHEME_SWITCH) {
  box(0, .08, 0, .76, .16, .66, 0x576273);
  const housingY = SCHEME_SWITCH.y + .04, housingBottom = housingY - .305;
  box(0, (.16 + housingBottom) / 2, 0, .46, housingBottom - .16, .4, 0x3d4855);
  box(0, housingY, -.02, .95, .61, .32, 0x352a43);
  if (panel === WAVE_BUTTON) box(0, standingScreenY + .034, .1865, .926, .58, .093, 0x172132, 0x4c5a6a, 0x8498ab);
  else box(0, SCHEME_SWITCH.y, .165, .66, .20, .07, 0xa64a58);
}
export function reachesSchemeSwitch(p, facing, mode, bare = false) {
  if (bare) return false;
  const panel = schemeSwitchFor(mode);
  if (!p || facing.z >= -.001) return false;
  const t = (panel.z + panel.face - p.z) / facing.z;
  return t >= 0 && t <= panel.reach &&
    Math.abs(p.x + t * facing.x - panel.x) <= .5 &&
    Math.abs(p.y + t * facing.y - panel.y) <= .32;
}
// Each wave moves the steelwork over the same 48 simulation ticks on every client.
export const WAVE_PLATFORM_TICKS = 48;
const waveShape = wave => (Math.max(1, Math.trunc(wave) || 1) - 1) % 6;
const deckY = [6.5, 7.1, 7.55, 6.85, 6.35, 7.2];
function waveMotion(wave, ticks) {
  const t = Math.min(1, Math.max(0, Math.floor(ticks) / WAVE_PLATFORM_TICKS));
  return { old: waveShape(wave - 1), next: waveShape(wave), blend: t * t * (3 - 2 * t) };
}
// Separate atlas islands follow each stone slab as it rises and changes size.
export function platformPaintPoint(board,x,z) {
  const u=(x-board.xMin)/(board.xMax-board.xMin)-.5;
  const v=(z-board.zMin)/(board.zMax-board.zMin)-.5;
  if (board.wavePlatform === 'deck') return {x:-4+u*19.4,z:-4+v*19.4};
  const i=Number(board.wavePlatform.slice(5));
  const lane=i%2, band=i>>2;
  return i%4<2
    ? {x:-9+8*lane+u*6.4,z:8+4*band+v*3}
    : {x:8+4*band+u*3,z:-8+8*lane+v*6.4};
}

export function paintPlatformAt(walls,x,z,y,reach=.14) {
  let hit=null;
  for (const b of walls) {
    if (!b.wavePlatform || x<b.xMin || x>b.xMax || z<b.zMin || z>b.zMax) continue;
    if (b.yMax>y+.10 || y-b.yMax>reach || (hit && b.yMax<=hit.yMax)) continue;
    hit=b;
  }
  return hit;
}

export function platformTopRay(walls,eye,dir,limit) {
  if (dir.y>=-1e-6) return null;
  let best=null;
  for(const b of walls) {
    if (!b.wavePlatform) continue;
    const t=(b.yMax-eye.y)/dir.y;
    if(t<0 || t>limit || (best && t>=best.t)) continue;
    const x=eye.x+t*dir.x,z=eye.z+t*dir.z;
    if(x>=b.xMin && x<=b.xMax && z>=b.zMin && z<=b.zMax) best={x,y:b.yMax,z,t,board:b};
  }
  return best;
}

// The tap, the actual grab and its quarter-metre follow-through agree.
export const pickupReach = item => item.onHatch ? 3.1 : 2.4;

// A loose pickup can be targeted once the dispenser has finished presenting it.
export function pickupAvailable(item) {
  return !!item && item.holder < 0 && !(item.wearer >= 0) && item.y > -10 &&
    !item.away && !item.inFlight && item.rack == null && item.grabber == null;
}

export function wavePlatformTop(wave, elapsedTicks = WAVE_PLATFORM_TICKS) {
  const { old, next, blend } = waveMotion(wave, elapsedTicks);
  return deckY[old] + (deckY[next] - deckY[old]) * blend;
}
const platformFrames = new Map();
export function wavePlatforms(wave = 0, elapsedTicks = WAVE_PLATFORM_TICKS) {
  const { old, next, blend } = waveMotion(wave, elapsedTicks);
  const frame = blend === 1 || old === next ? WAVE_PLATFORM_TICKS : Math.max(0, Math.floor(elapsedTicks));
  const key = (old === next ? 6 : next) * (WAVE_PLATFORM_TICKS + 1) + frame;
  if (platformFrames.has(key)) return platformFrames.get(key);
  const top = wavePlatformTop(wave, elapsedTicks), boards = [];
  function board(id, x, z, w, d, h, y, color) {
    boards.push({type:'box', platform:true, lift:true, wavePlatform:id, color,
      xMin:x-w/2, xMax:x+w/2, zMin:z-d/2, zMax:z+d/2, yMin:y-h, yMax:y});
  }
  // The central deck always supports the entire 32-place spiral of gun elevators.
  board('deck', 0, 0, 19.4, 19.4, .62, top, 0x61788b);
  for (let i = 0; i < 8; i++) {
    const axis = i >> 1, lane = i % 2 ? 1 : -1;
    const satellite = phase => {
      const angle = phase * Math.PI / 3 + i * Math.PI / 4;
      return { height: .15 + Math.sin(angle) * .85, span: 5.1 + Math.cos(angle) * 1.8,
        depth: 2.8 + .72 * Math.sin(angle) };
    };
    const a = satellite(old), b = satellite(next);
    const mix = field => a[field] + (b[field] - a[field]) * blend;
    const radius = 12, parallel = lane * 5.1, span = mix('span'), depth = mix('depth');
    const ns = axis % 2 === 0, side = axis < 2 ? 1 : -1;
    board('step-' + i, ns ? parallel : side*radius, ns ? side*radius : parallel,
      ns ? span : depth, ns ? depth : span, .37, top+mix('height'), i%2 ? 0x729b99 : 0x8b87a1);
  }
  platformFrames.set(key, boards);
  return boards;
}
export const STAGE_RADIO = Object.freeze({ x: 7.8, z: 1.5, yaw: 90, faceY: standingScreenY });
export const BALLOON_NOZZLE = Object.freeze({ x: 0, y: 1, z: 9 });
export const STAGE_GUN_NAMES = ['pistol', 'smg', 'shotgun', 'railgun'];
export const rackSlotX = index => (index - (STAGE_GUN_NAMES.length - 1) / 2) * STAGE_RACK.spacing;

export const NADE_TABLE = Object.freeze({ x: -5.5, z: -8, height: .84, width: 2.9, depth: .8, spacing: .9 });
export const NADE_SLOTS = Object.freeze([
  { effect: 'smoke', color: 0x80caca, seconds: 4.5 },
  { effect: 'flash', color: 0xe6c67b, seconds: .5 },
  { effect: 'bang', color: 0xe39878, seconds: 1.2 },
]);
export const nadeSlotX = index => (index - 1) * NADE_TABLE.spacing;
export const tableNade = item => item && NADE_SLOTS.find(slot => slot.effect === item.effect && item.id === 'house-nade-' + slot.effect);
export function buildNadeTable(box) {
  const { width, height, depth } = NADE_TABLE;
  box(0, (height - .12)/2, 0, width - .14, height - .12, depth - .12, 0x384a53, 0x29363d, 0x53616a);
  box(0, height - .06, 0, width, .12, depth, 0x66757b, 0x46535b, 0x819096);
}

// 🎧 The gear table: the nade table's twin on the rack's east side, three pairs of headphones on it (armory.mjs phonesFor), a speaker grille along its front.
export const GEAR_TABLE = Object.freeze({ x: 5.5, z: -8, height: .84, width: 2.4, depth: .8, spacing: .72 });
export const gearSlotX = index => (index - 1) * GEAR_TABLE.spacing;
export function buildGearTable(box) {
  const { width, height, depth } = GEAR_TABLE;
  box(0, (height - .12)/2, 0, width - .14, height - .12, depth - .12, 0x2c2638, 0x201b2a, 0x463c58);
  box(0, height - .06, 0, width, .12, depth, 0x3d3450, 0x2a2338, 0x5b4d75);
  for (const x of [-.72, 0, .72]) {
    box(x, .38, depth / 2 - .055, .34, .34, .02, 0x15131b);
    box(x, .38, depth / 2 - .04, .12, .12, .02, 0xff3fa4);
  }
}

export function buildRadioTable(box) {
  const y = STAGE_RADIO.faceY, tabletop = y - .35;
  for (const x of [-.81, .81]) for (const z of [-.30, .30])
    box(x, tabletop / 2, z, .072, tabletop, .072, 0x64747a, 0x465357, 0x94a1a4);
  box(0, tabletop, 0, 1.86, .09, .84, 0x8a5b3d, 0x633f31, 0xba8a5f);
  for (const x of [-.47, .47])
    box(x, y - .288, 0, .16, .034, .31, 0x20252b);
  box(0, y, 0, 1.24, .545, .39, 0xc98243, 0x90502d, 0xeab478);
  box(0, y, -.197, 1.19, .49, .014, 0x273a42);
  // Handle, antenna socket and telescoping rod.
  for (const x of [-.24, .24]) box(x, y + .325, .03, .047, .125, .055, 0x37424a, 0x59626a, 0x9aa4a7);
  box(0, y + .39, .03, .52, .041, .061, 0x35424a, 0x48565c, 0x6c787a);
  box(-.49, y + .29, .09, .065, .047, .068, 0x586870);
  box(-.49, y + .41, .09, .028, .24, .028, 0xb9c9cd);
  box(-.49, y + .68, .09, .016, .3, .016, 0xe0eaea);
  box(-.49, y + .83, .09, .036, .023, .036, 0xf2cc88);
}

export function buildGunRack(box) {
  const { height, spacing } = STAGE_RACK;
  const halfSpan = (STAGE_GUN_NAMES.length - 1) * spacing / 2;
  const end = halfSpan + .8;
  for (const x of [-end, end]) {
    box(x, height / 2, 0, .1, height, .18, 0x808996, 0x495260, 0x596271);
    box(x, .04, 0, .32, .08, .8, 0x737d89, 0x495260, 0x596271);
  }
  box(0, height - .11, 0, end * 2 + .18, .22, .48, 0x909bab, 0x354052, 0x505f72);
  for (let index = 0; index < STAGE_GUN_NAMES.length; index++) {
    const x = rackSlotX(index);
    for (const end of [-1, 1]) {
      box(x + end * .61, height + .13, .105, .035, .26, .055, 0xb4c1ca, 0x64707e, 0x899aaf);
    }
    box(x, height + .22, .105, 1.24, .035, .055, 0x9dacbd, 0x728397, 0x899aaf);
  }
}

export function buildDispenser(box) {
  box(0, 0.13, 0, 1.9, 0.26, 1.55, 0x426073, 0x253a4a, 0x2d475b);
  box(0, 0.51, 0, 1.45, 0.5, 1.12, 0xffb54e, 0xc86937, 0xff974c);
  box(0, 0.82, 0, 0.54, 0.13, 0.52, 0x426073, 0x253a4a, 0x2d475b);
  box(0, 0.94, 0, 0.18, 0.12, 0.18, 0xffeb9d);
}

export function stageFurnitureBoxes(practice = true, bare = false) {
  if (bare) return [];
  const boxes = [];
  function place(fixture, build, ox, oy, oz, yaw = 0, platform = false) {
    const radians = yaw * Math.PI / 180, c = Math.cos(radians), s = Math.sin(radians);
    build((x, y, z, w, h, d) => {
      const cx = ox + x * c + z * s, cz = oz - x * s + z * c;
      const rx = (Math.abs(c) * w + Math.abs(s) * d) / 2;
      const rz = (Math.abs(s) * w + Math.abs(c) * d) / 2;
      boxes.push({ type: 'box', fixture, ...(platform && { platform:true }), xMin: cx-rx, xMax: cx+rx, yMin: oy+y-h/2, yMax: oy+y+h/2, zMin: cz-rz, zMax: cz+rz });
    });
  }
  const panel = schemeSwitchFor(practice, bare);
  place('schemeSwitch', box => buildSchemeSwitch(box, panel), panel.x, panel.y - SCHEME_SWITCH.y, panel.z);
  if (practice !== true && practice !== 'practice') return boxes;
  place('cleanPad', buildCleanPad, CLEAN_PAD.x, 0, CLEAN_PAD.z, 0, true);
  boxes.push(...TRAMPOLINE_STEPS, ...TRAMPOLINE_POSTS);
  place('flagpole', buildFlagMast, STAGE_FLAG.x, 0, STAGE_FLAG.z);
  place('nadeTable', buildNadeTable, NADE_TABLE.x, 0, NADE_TABLE.z);
  place('gearTable', buildGearTable, GEAR_TABLE.x, 0, GEAR_TABLE.z);
  place('rack', buildGunRack, 0, 0, STAGE_RACK.z);
  place('radio', buildRadioTable, STAGE_RADIO.x, 0, STAGE_RADIO.z, STAGE_RADIO.yaw);
  place('dispenser', buildDispenser, BALLOON_NOZZLE.x, BALLOON_NOZZLE.y - 1, BALLOON_NOZZLE.z);
  return boxes;
}

// Flying Heads keeps its original level-sight activation.
export const SCHEME_ROWS = Object.freeze([
  {mode:'practice', label:'Sampler', offset:.18},
  {mode:'flying-heads', label:'Flying Heads', offset:0},
  {mode:'tower-trampoline', label:'Tower Trampoline', offset:-.18},
]);
export const stageModes = Object.freeze([...SCHEME_ROWS.map(row => row.mode), TRAINING]);
export function schemeScreenRow(screen, eye, ray) {
  if (!eye || !ray || ray.z >= -.001) return null;
  const t = (screen.z + screen.face - eye.z) / ray.z;
  if (t < 0) return null;
  const x = eye.x + t * ray.x, y = eye.y + t * ray.y;
  if (Math.abs(x-screen.x) > .47 || Math.abs(y-screen.y) > .28) return null;
  if (screen === WAVE_BUTTON) {
    // One glass-covered switch in the bowl. The old menu's other rows
    // aren't targets here, even if requested by a stale client.
    if (Math.hypot(x-screen.x, y-screen.y) > .21) return null;
    return { mode: 'flying-heads', label: 'Waves', at: { x, y, z: screen.z + screen.face } };
  }
  const offset = y-screen.y;
  const row = SCHEME_ROWS.reduce((best,r) => Math.abs(r.offset-offset) < Math.abs(best.offset-offset) ? r : best);
  return {...row, at:{x, y, z:screen.z + screen.face}};
}
