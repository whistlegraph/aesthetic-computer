// One sparse surface grid for every pigment on the round roof.
// Source-over keeps the order of overlapping marks.
import { WALK } from './bowl-walk.mjs';
import { BOWL_COURT, GLOW_INK, sprayWidth } from './skate-bowl.mjs';
import { PAINT_HALF, RIM_SCALE, extraRun, groundScale, paintScale, radiusAtRun } from './bowl-surface.mjs';

export { PAINT_HALF };
export const PAINT_SIZE = 1024, PAINT_TILE = 32;
const across = PAINT_SIZE / PAINT_TILE, pixels = PAINT_TILE * PAINT_TILE;
export const PAINT_SCALE = PAINT_SIZE / (2 * PAINT_HALF);
const scale = PAINT_SCALE;

function bankFrame(x, z, reach) {
  const r = Math.hypot(x, z);
  if (!r || r + reach <= BOWL_COURT) return null;
  return { nx:x/r, nz:z/r, base:extraRun(r) };
}

// The platform and court retain their original 32x32 tile IDs. Append
// the additional ring outside the v1 walkway so the importer can use
// the same pixel and tile addresses to read the old top-down grid.
const border = Math.ceil((WALK.outer*RIM_SCALE-PAINT_HALF)*scale/PAINT_TILE);
export const PAINT_PAD = border*PAINT_TILE;
export const BOWL_SIZE = PAINT_SIZE + 2*PAINT_PAD;
export const BOWL_SPAN = BOWL_SIZE / scale;
const width = BOWL_SIZE / PAINT_TILE;
export const PAINT_TILES = width * width;
export const V1_PAD = 96, V1_TILES = ((PAINT_SIZE + 2*V1_PAD)/PAINT_TILE)**2;
const ids = new Uint16Array(PAINT_TILES), slots = new Uint16Array(PAINT_TILES);
let next = across*across, outer = V1_TILES;
for (let slot=0; slot<PAINT_TILES; slot++) {
  const x = slot%width-border, y = Math.floor(slot/width)-border;
  const edge = Math.max(-x, -y, x+1-across, y+1-across);
  const id = edge <= 0 ? y*across+x : edge <= V1_PAD/PAINT_TILE ? next++ : outer++;
  ids[slot] = id;
  slots[id] = slot;
}
export const paintSlot = id => slots[id];
export const keyOf = (x,y) => ids[((y+PAINT_PAD)>>5)*width + ((x+PAINT_PAD)>>5)];
const offsetOf = (x, y) => ((y & 31) * PAINT_TILE + (x & 31)) * 4;
const hash = (x, y, seed) => {
  let n = Math.imul(x, 73856093) ^ Math.imul(y, 19349663) ^ Math.imul(seed, 83492791);
  n = Math.imul(n ^ (n >>> 15), 0x85ebca6b);
  return ((n ^ (n >>> 13)) >>> 0) / 4294967296;
};
function encode(bytes) {
  // Runs alternate between transparent pixels and literal RGBA. Each run is
  // at most 128 pixels, so an empty tile costs only eight control bytes.
  const packed = [];
  for (let i = 0; i < pixels; ) {
    const empty = bytes[i * 4 + 3] === 0,
      start = i++;
    while (i < pixels && i - start < 128 && (bytes[i * 4 + 3] === 0) === empty) i++;
    packed.push((empty ? 128 : 0) + i - start - 1);
    if (!empty) for (let k = start * 4; k < i * 4; k++) packed.push(bytes[k]);
  }
  return btoa(String.fromCharCode(...packed));
}
function decode(text) {
  if (typeof text !== 'string' || text.length > 7000) return null;
  let raw;
  try {
    raw = atob(text);
  } catch {
    return null;
  }
  const out = new Uint8Array(pixels * 4);
  let at = 0,
    pos = 0;
  while (at < raw.length && pos < pixels) {
    const control = raw.charCodeAt(at++),
      count = (control & 127) + 1;
    if (count + pos > pixels) return null;
    if (control < 128) {
      if (at + 4 * count > raw.length) return null;
      for (let i = pos * 4; i < (pos + count) * 4; i++) out[i] = raw.charCodeAt(at++);
    }
    pos += count;
  }
  return pos === pixels && at === raw.length ? out : null;
}

export const sprayRadius = (distance,pressure=1,size=0) => Math.min(1.45,
  (.082+.056*distance+.045*Math.max(0,distance-3))*(.65+.35*pressure)*sprayWidth(size));

// A falling grain and the stroke on the server use this same mask.
function sprayAmount(u,v,t,seed,pressure,density) {
  if (t>=1) return 0;
  const grain=hash(u,v,seed), mist=(1-t*t)**1.5;
  if (grain>(.15+1.12*mist)*density) return 0;
  return Math.round((38+176*mist)*pressure*(.84+.32*grain));
}

// Pick the centre of an inked pixel of a single airborne dab. Sampling a
// few candidates avoids rasterizing a whole brush for each particle.
export function landingPixel(arc,tip,radius) {
  const {x,z,seed,distance}=arc;
  const frame=bankFrame(x,z,radius+.02), mid=PAINT_SIZE/2;
  const k=scale*paintScale(Math.hypot(x,z));
  const pressure=(tip.pressure ?? 1)*.65, density=1/(1+.25*Math.max(0,distance-3));
  const angle=arc.angle ?? tip.angle, fan=Number.isFinite(angle);
  const c=fan ? Math.cos(angle) : 1, s=fan ? Math.sin(angle) : 0;
  return (a,r)=>{
    for (let i=0;i<10;i++,a+=2.4,r*=.84) {
      const wide=r*Math.cos(a), short=r*Math.sin(a)/(fan ? 3 : 1);
      const u=Math.floor(mid+(x+c*wide-s*short)*k);
      const v=Math.floor(mid+(z+s*wide+c*short)*k);
      const mx=(u+.5-mid)/scale, mz=(v+.5-mid)/scale;
      const q=Math.hypot(mx,mz), inv=groundScale(q), reach=q*inv;
      if (reach>WALK.outer) continue;
      const px=mx*inv, pz=mz*inv;
      const offset=frame ? extraRun(reach)-frame.base : 0;
      const dx=px-x+offset*(frame?.nx ?? 0), dz=pz-z+offset*(frame?.nz ?? 0);
      const across=fan ? dz*c-dx*s : 0;
      const d=Math.sqrt(dx*dx+dz*dz+8*across*across);
      if (sprayAmount(u,v,d/radius,seed,pressure,density)) return {x:px,z:pz};
    }
    return null;
  };
}

// Use the first contact as the anchor so a slow sweep can't build a run.
// Both the local preview and the room measure elapsed seconds, not frame count.
export function wetSpray(owner, point, time, continuous) {
  let wet = owner.wetSpot;
  if (!continuous || !wet || time-wet.time > .35 || time < wet.time ||
      Math.hypot(point.x-wet.x,point.z-wet.z,(point.y ?? 0)-wet.y) > .085) {
    owner.wetSpot = {x:point.x,y:point.y ?? 0,z:point.z,time,dose:0};
    return;
  }
  const before = wet.dose;
  wet.dose = Math.min(3,before+(time-wet.time)*(point.pressure ?? 1));
  wet.time = time;
  if (wet.dose > .55 && wet.dose > before) return [wet.x,wet.z,before,wet.dose];
}

export const settledAlpha = (id, pixel) => 64 + Math.floor(32 * hash(id, pixel, 17));

function weatherTile(id, b) {
  let changed = false;
  for (let i = 0; i < b.length; i += 4) {
    const a = b[i + 3];
    if (!a) continue;
    const residue = settledAlpha(id, i / 4);
    if (a > residue) {
      b[i + 3] = Math.max(residue, Math.round(a * .72));
      changed = true;
    }
    const r = b[i], g = b[i + 1], blue = b[i + 2];
    if (Math.max(r, g, blue) - Math.min(r, g, blue) <= 80) continue;
    const gray = .2126 * r + .7152 * g + .0722 * blue;
    for (let k = i; k < i + 3; k++) b[k] = Math.round(b[k] * .7 + gray * .3);
    changed = true;
  }
  return changed;
}

export class BowlPaint {
  constructor(square = false) {
    this.square = square;
    this.tiles = new Map();
    this.revision = 0;
    this.generation = 0;
    this.epoch = 0;
    this.dirty = new Set();
  }
  clear() {
    this.tiles.clear();
    this.wash = null;
    this.dirty.clear();
    this.epoch++;
    this.revision++;
    this.generation++;
  }
  // Each breaker leaches color and shows more of the actual stone through
  // the paint. The same pores hold pigment from one wave to the next.
  weather() {
    const before = new Map();
    for (const [id, tile] of this.tiles) {
      if (tile.settled) continue;
      const b = tile.bytes;
      if (weatherTile(id, b)) {
        before.set(id, tile.rev);
        this.dirty.add(id);
      } else tile.settled = true;
    }
    this.finish();
    if (before.size) {
      // Five breakers take even opaque paint down to its residue. Keep
      // only their revision numbers for browsers that missed a few.
      const recent = (this.wash?.recent || []).slice(-4);
      recent.push(this.revision);
      this.wash = {revision:this.revision, before, recent};
    }
  }
  pixel(x, y, color, amount, mode = 'normal') {
    const pad = this.square ? 0 : PAINT_PAD;
    if (!amount || x < -pad || y < -pad || x >= PAINT_SIZE+pad || y >= PAINT_SIZE+pad) return;
    const id = keyOf(x, y);
    let tile = this.tiles.get(id);
    if (!tile) {
      tile = { bytes: new Uint8Array(pixels * 4) };
      this.tiles.set(id, tile);
    }
    const b = tile.bytes,
      i = offsetOf(x, y),
      sa = amount / 255,
      remains = ((1 - sa) * b[i + 3]) / 255,
      a = sa + remains;
    // Keep a phosphor grain's exact swatch when it covers more than the
    // old pigment. A light dusting still blends at the feathered edge.
    const phosphor = color === GLOW_INK && mode === 'normal' && sa >= remains;
    const backdropAlpha = b[i + 3] / 255;
    for (let k = 0; k < 3; k++) {
      const source = (color >> (16 - 8 * k)) & 255,
        backdrop = b[i + k];
      // Apply the blend only to pigment already present. Unpainted marble
      // remains transparent to the renderer, and a fresh stroke keeps its hue.
      const blended =
        mode === 'screen'
          ? 255 - ((255 - source) * (255 - backdrop)) / 255
          : mode === 'multiply'
            ? (source * backdrop) / 255
            : source;
      const ink = source + (blended - source) * backdropAlpha;
      b[i + k] = phosphor ? source : Math.round((ink * sa + backdrop * remains) / a);
    }
    b[i + 3] = Math.round(a * 255);
    tile.settled = false;
    this.dirty.add(id);
  }
  brush(x, z, radius, opacity, apply, frame = this.square ? null : bankFrame(x, z, radius), walkway = false) {
    const pad = this.square ? 0 : PAINT_PAD;
    const limit = ((walkway ? WALK.outer : PAINT_HALF)*scale*RIM_SCALE)**2;
    const mid = PAINT_SIZE / 2;
    const k = frame ? paintScale(Math.hypot(x,z)) : 1;
    const cx = mid + x*k*scale, cy = mid + z*k*scale;
    // Bound a bank segment by BOTH mapped endpoints. In the steepest
    // band a small horizontal motion travels nearly six times as far.
    const r = radius * scale * (frame ? RIM_SCALE : 1);
    const loX = Math.max(-pad, Math.floor((frame?.left ?? cx) - r));
    const hiX = Math.min(PAINT_SIZE+pad-1, Math.ceil((frame?.right ?? cx) + r));
    const loY = Math.max(-pad, Math.floor((frame?.top ?? cy) - r));
    const hiY = Math.min(PAINT_SIZE+pad-1, Math.ceil((frame?.bottom ?? cy) + r));
    for (let v = loY; v <= hiY; v++) {
      for (let u = loX; u <= hiX; u++) {
        let dx, dz;
        if (frame) {
          const mx = u+.5-mid, mz = v+.5-mid, q2 = mx*mx+mz*mz;
          if (q2 > limit) continue;
          const q = Math.sqrt(q2)/scale, inv = groundScale(q);
          const offset = extraRun(q*inv) - frame.base;
          dx = mx*inv/scale - x + offset*frame.nx;
          dz = mz*inv/scale - z + offset*frame.nz;
        } else {
          dx = (u+.5-cx)/scale;
          dz = (v+.5-cy)/scale;
        }
        const amount = opacity(u, v, dx, dz);
        if (amount) apply(u, v, amount);
      }
    }
  }
  segmentPixels(from, to, radius, color, mode, opacity, stroke) {
    if (![from.x, from.z, to.x, to.z].every(Number.isFinite)) return;
    const dx = to.x - from.x,
      dz = to.z - from.z,
      length = Math.hypot(dx, dz);
    if (length > 2) return;
    // Both endpoints and every sample on a bank need the same local axes.
    // Flat strokes can still be scanned in short sections.
    const frame = this.square ? null : bankFrame(from.x + dx / 2, from.z + dz / 2, radius + length / 2 + .02);
    const sections = frame ? 1 : Math.max(1, Math.ceil(length / 0.18));
    const start = frame ? extraRun(Math.hypot(from.x, from.z)) - frame.base : 0;
    const end = frame ? extraRun(Math.hypot(to.x, to.z)) - frame.base : 0;
    const nx = frame?.nx ?? 0, nz = frame?.nz ?? 0;
    const vx = dx + nx * (end - start), vz = dz + nz * (end - start);
    if (frame) {
      const a = paintScale(Math.hypot(from.x,from.z))*scale;
      const b = paintScale(Math.hypot(to.x,to.z))*scale;
      const mid = PAINT_SIZE/2;
      frame.left = mid + Math.min(from.x*a, to.x*b);
      frame.right = mid + Math.max(from.x*a, to.x*b);
      frame.top = mid + Math.min(from.z*a, to.z*b);
      frame.bottom = mid + Math.max(from.z*a, to.z*b);
    }
    // In the fan's short direction a dot is three times narrower. Measure
    // the projection in that same space to keep diagonal passes seamless.
    const fan = stroke?.[0] === 'spray' && Number.isFinite(to.angle);
    const sx=fan ? -Math.sin(to.angle) : 0, sz=fan ? Math.cos(to.angle) : 0;
    const short=vx*sx+vz*sz;
    const span2 = vx * vx + vz * vz + 8*short*short;
    for (let n = 0; n < sections; n++) {
      const t = (n + 0.5) / sections,
        x = from.x + dx * t,
        z = from.z + dz * t;
      this.brush(x, z, radius + (frame ? 0 : length / (2 * sections)) + 0.02, (u, v, s, h) => {
        const px = s + t * dx - nx * start, pz = h + t * dz - nz * start;
        const across=px*sx+pz*sz;
        const along = span2 ? Math.max(0, Math.min(1, (px * vx + pz * vz+8*across*short) / span2)) : 0;
        if (Math.min(sections - 1, Math.floor(along * sections)) !== n) return;
        const d = fan ? Math.sqrt((px-along*vx)**2+(pz-along*vz)**2+8*(across-along*short)**2) :
          Math.hypot(px - along * vx, pz - along * vz);
        if (d <= radius + .015) return opacity(u,v,d,along);
      }, (u,v,amount) => this.pixel(u,v,color,amount,mode), frame, !this.square && stroke?.[0] === 'spray');
    }
    // Only the room records strokes. Capture the tiles' input revisions
    // before finish stamps them all with the same output revision.
    const before = stroke && this.onStroke && this.dirty.size
      ? Array.from(this.dirty, id => [id, this.tiles.get(id).rev || 0]) : null;
    this.finish();
    if (before) this.onStroke(stroke, before, this.revision);
  }
  line(from, to, radius, color, opacity, seed = 0, mode = 'normal') {
    this.segmentPixels(from,to,radius,color,mode,(u,v,d)=>{
      const edge=Math.min(1,Math.max(0,(radius+.012-d)*scale));
      return Math.round(opacity*edge*(.58+.42*hash(u,v,seed)));
    });
  }
  drip([x,z,before,dose], color) {
    // Run down the bank toward the court. On level ground the wet spot
    // spreads into shorter fingers. Stamp only the new length and its bead.
    const r = Math.hypot(x,z), bank = !this.square && r > BOWL_COURT && r <= PAINT_HALF;
    const run = r + extraRun(r);
    const dx = r > .1 ? -x/r : 0, dz = r > .1 ? -z/r : 1;
    for (const [offset, delay, speed] of [[0,.55,.64],[-.092,.94,.4],[.108,1.36,.51]]) {
      if (dose <= delay) continue;
      const length = t => Math.max(0,t-delay)*speed*(bank ? 1 : .52);
      const a = length(before), b = length(dose);
      const steps = Math.ceil((b-a)/.018);
      for (let i=1;i<=steps;i++) {
        const d = a+(b-a)*i/steps;
        const side = offset*(1+d*.5)+.014*Math.sin(12*d+offset*35);
        const width = i===steps ? .047 : .028;
        const advance = bank ? r - radiusAtRun(run-d) : d;
        this.brush(x+advance*dx+side*dz,z+advance*dz-side*dx,width,
          (u,v,s,h)=>Math.round(198*Math.max(0,1-(s*s+h*h)/(width*width))),
          (u,v,amount)=>this.pixel(u,v,color,amount,'normal'),undefined,!this.square);
      }
    }
  }
  spray(from, to, color, seed, distance, run) {
    // A close pass lays a solid line. Pull away for a diffuse fan of droplets.
    const pressure = to.pressure ?? 1;
    const radius = sprayRadius(distance,pressure,to.size);
    const density = 1/(1+.25*Math.max(0,distance-3));
    // Finish with the main stroke so the room replicates both in one revision.
    if (run) this.drip(run,color);
    this.segmentPixels(from || to,to,radius,color,'normal',
      (u,v,d)=>sprayAmount(u,v,d/radius,seed,pressure,density), run ? ['spray',from,to,color,seed,distance,run] : ['spray',from,to,color,seed,distance]);
  }
  chalk(from, to, swatch, seat, speed = 2, pressure = 1, previousPressure = pressure) {
    const red = Math.round((swatch >> 16) * 0.64 + 255 * 0.36);
    const green = Math.round(((swatch >> 8) & 255) * 0.64 + 250 * 0.36);
    const blue = Math.round((swatch & 255) * 0.64 + 229 * 0.36);
    const color=(red<<16)|(green<<8)|blue;
    const fast=Math.max(0,Math.min(1,speed/9));
    this.segmentPixels(from || to,to,.113,color,'screen',(u,v,d,along)=>{
      // A patch spans about four pixels of marble. The surrounding teeth
      // break the powder into irregular islands without moving the core.
      const cluster = hash(u>>2,v>>2,seat+31);
      const grain = hash(u,v,seat+97);
      const core = .022+.010*(1-fast), edge=core+.012+.024*cluster;
      let opacity;
      if (d<=core) {
        opacity=(185-37*fast)*(.82+.18*grain);
      } else if (d<edge) {
        const fringe=1-(d-core)/(edge-core);
        if (grain<(1-fringe)*(.39+.28*fast)) return;
        opacity=(50+125*fringe)*(.40+.60*grain);
      } else {
        const proximity=Math.max(0,1-(d-edge)/(.04+.025*fast));
        if (grain>proximity*(.11+.31*cluster+.14*fast)) return;
        opacity=(45+44*cluster)*proximity;
      }
      const load = previousPressure + (pressure - previousPressure) * along;
      return Math.round(opacity * load);
    }, this.onStroke && ['chalk', from, to, swatch, seat, speed, pressure, previousPressure]);
  }
  blood(x, z, size, shade) {
    const radius = Math.max(0.035, Math.min(2, size * 0.48)),
      color = [0x921626, 0x75121b, 0xa32d31][shade % 3];
    this.brush(x, z, radius * 1.18, (u, v, dx, dz) => {
      const noise = hash(u, v, shade + 17),
        d = Math.hypot(dx, dz) / radius;
      if (d < 0.78 + noise * 0.38) return Math.round((0.66 + 0.28 * noise) * 255);
    }, (u,v,amount) => this.pixel(u,v,color,amount));
    this.finish();
  }
  footprint(x, z, yaw, seat, side) {
    const a = (yaw * Math.PI) / 180,
      c = Math.cos(a),
      s = Math.sin(a);
    let color;
    this.brush(x, z, 0.19, (u, v, dx, dz) => {
      const along = dx * s + dz * c,
        across = (dx * c - dz * s) * side;
      const width = Math.abs(along) < 0.065 ? 0.044 : 0.062;
      const heel = along < -0.075;
      if (Math.abs(along) > 0.155 || Math.abs(across) > width - 0.85 * Math.max(0, Math.abs(along) - 0.12))
        return;
      if ((along + (heel ? 0 : Math.abs(across) * 0.55) + 1) % (0.044 + 0.004 * (seat % 3)) < 0.016) return;
      color = heel ? 0x777a75 : 0x9b9b92;
      return Math.round(70 + 75 * hash(u, v, seat));
    }, (u,v,amount) => this.pixel(u,v,color,amount));
    this.finish();
  }
  finish() {
    if (!this.dirty.size) return;
    const rev = ++this.revision;
    this.generation++;
    for (const id of this.dirty) {
      const t = this.tiles.get(id);
      t.rev = rev;
      t.encoded = null;
    }
    this.dirty.clear();
  }
  packet(id) {
    const t = this.tiles.get(id);
    return [id, t.rev, (t.encoded ||= encode(t.bytes))];
  }
  apply([id, rev, raw], ack) {
    if (
      !Number.isInteger(id) ||
      id < 0 ||
      id >= (this.square ? across*across : PAINT_TILES) ||
      !Number.isSafeInteger(rev) ||
      rev < 1 ||
      (this.tiles.get(id)?.rev || 0) >= rev
    )
      return false;
    const bytes = decode(raw);
    if (!bytes) return false;
    return this.install(id, { rev, bytes, encoded: raw }, ack);
  }
  install(id, tile) {
    this.tiles.set(id, tile);
    const rev = tile.rev;
    this.revision = Math.max(this.revision, rev);
    this.generation++;
    return true;
  }
  // Replay on confirmed pixels only. A local preview may already contain
  // this pass, and a late join snapshot may already be further ahead.
  applyStroke({stroke, ids, revision, ack}) {
    const [kind, ...args] = stroke;
    if (kind !== 'spray' && kind !== 'chalk') return;
    const pass = new BowlPaint(this.square);
    const targets = [];
    for (const id of ids) {
      const pending = this.pending?.get(id);
      const base = pending ? pending.original : this.tiles.get(id);
      if (base && base.rev >= revision) continue;
      if (base?.rev > 0) pass.tiles.set(id, {bytes:base.bytes.slice()});
      targets.push(id);
    }
    if (!targets.length) return;
    pass[kind](...args);
    for (const id of targets) {
      const tile = pass.tiles.get(id);
      if (tile) this.install(id, {rev:revision, bytes:tile.bytes}, ack);
    }
  }
}

// Show the local pass in the same texture upload as the marble. Preserve
// the last server tile until it is replaced, or the prediction times out.
export class LocalBowlPaint extends BowlPaint {
  pending = new Map();
  previewRevision = 0;
  // Only tiles confirmed at the exact pre-wave revision are sent this way.
  // Keep locally sprayed pixels on top until the room catches up.
  applyWash({revision, ids}, now = performance.now()) {
    const tiles = new Map();
    for (const id of ids) {
      const pending = this.pending.get(id);
      const visible = this.tiles.get(id);
      const tile = pending ? pending.original : visible;
      if (!tile || tile.rev <= 0 || tile.rev >= revision) continue;
      const before = tile.bytes, after = before.slice();
      weatherTile(id, after);
      tiles.set(id, {before, after});
      if (pending) {
        pending.original = {rev:revision, bytes:after};
        copyUnchanged(visible.bytes, before, after);
        visible.rev = --this.previewRevision;
      } else this.tiles.set(id, {rev:revision, bytes:after});
    }
    if (!tiles.size) return;
    this.detail = null;
    this.fade = {start:now, tiles};
    this.revision = Math.max(this.revision, revision);
    this.generation++;
  }
  // The second texture half holds the pre-wave color. Newly edited pixels
  // are identical in both halves, even mid-fade on an otherwise old tile.
  beforeWash(id, bytes) {
    const tile = this.fade.tiles.get(id);
    if (!tile) return bytes;
    if (tile.after === bytes) return tile.before;
    const from = bytes.slice();
    copyUnchanged(from, tile.after, tile.before);
    return from;
  }
  // Decode before publishing. Never roll back a newer live mark or paint over
  // a local spray preview while its server confirmation is in flight.
  restore(rows) {
    if (!Array.isArray(rows) || rows.length > PAINT_TILES) return 0;
    const saved = new BowlPaint();
    for (const row of rows)
      if (!Array.isArray(row) || !saved.apply(row)) return 0;
    this.mergeTiles(saved.tiles);
    return saved.revision;
  }
  // Publish a validated region together. A temporary overview has rev 0
  // and must never win over a server tile or a pending local spray.
  mergeTiles(tiles) {
    for (const [id, tile] of tiles) {
      const preview = this.pending.get(id);
      const previous = preview ? preview.original : this.tiles.get(id);
      if (previous && previous.rev >= tile.rev) continue;
      if (preview) {
        // Only the predicted stroke needs to stay. Resolve the untouched
        // pixels underneath it even if its acknowledgement is still away.
        if (previous?.rev === 0) {
          const visible = this.tiles.get(id);
          copyUnchanged(visible.bytes, previous.bytes, tile.bytes);
          visible.rev = --this.previewRevision;
        }
        preview.original = tile;
      }
      else this.tiles.set(id, tile);
      this.revision = Math.max(this.revision, tile.rev);
    }
    this.generation++;
  }
  preview(at, point, color, seed, distance, seq) {
    const last = this.last;
    const gap = last ? Math.hypot(last.x-point.x,last.y-point.y,last.z-point.z) : Infinity;
    const join=gap<1.5 && at-this.lastAt<1000 && last.size===point.size && last.fan===point.fan;
    if (join && gap < .035 && at-this.lastAt < 60) return;
    this.last = point;
    this.lastAt = at;
    this.lastSeq = seq;
    this.spray(join ? last : null,point,color,seed,distance,wetSpray(this,point,at/1000,join));
  }
  pixel(x,y,...ink) {
    const id=keyOf(x,y);
    if (!this.pending.has(id)) {
      const original=this.tiles.get(id);
      this.pending.set(id,{original});
      if (original) this.tiles.set(id,{bytes:original.bytes.slice()});
    }
    this.pending.get(id).until=this.lastAt+1500;
    this.pending.get(id).seq=this.lastSeq;
    super.pixel(x,y,...ink);
  }
  finish() {
    if (!this.dirty.size) return;
    // Negative revisions are local only. Never advance the room's clock.
    this.generation++;
    const revision=--this.previewRevision;
    for (const id of this.dirty) this.tiles.get(id).rev=revision;
    this.dirty.clear();
  }
  install(id, tile, ack) {
    const saved = this.pending.get(id);
    if (saved?.original && tile.rev <= saved.original.rev) return false;
    if (saved && ack < saved.seq) {
      saved.original = tile;
      this.revision = Math.max(this.revision, tile.rev);
      return true;
    }
    this.pending.delete(id);
    return super.install(id, tile);
  }
  expire(now) {
    for (const [id, entry] of this.pending) {
      if (now<entry.until) continue;
      this.pending.delete(id);
      if (entry.original) this.tiles.set(id,entry.original);
      else { this.tiles.delete(id); this.epoch++; }
      this.generation++;
    }
  }
  clear() {
    super.clear();
    this.fade = this.detail = null;
    this.loading = this.previewed = false;
    this.regions = this.restoredThrough = undefined;
    this.pending.clear();
    this.last=null;
  }
}

function copyUnchanged(bytes, reference, replacement) {
  const dst = new Uint32Array(bytes.buffer), ref = new Uint32Array(reference.buffer);
  const src = new Uint32Array(replacement.buffer);
  for (let i=0; i<dst.length; i++) if (dst[i] === ref[i]) dst[i] = src[i];
}
