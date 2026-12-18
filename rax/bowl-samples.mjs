// The old grid is also a useful predictor for the denser surface. The
// checkpoint importer and both ends of the page transfer share this map.
import { BOWL_SIZE, PAINT_SIZE, PAINT_TILE, PAINT_SCALE, PAINT_TILES, V1_PAD, keyOf, paintSlot } from './bowl-paint.mjs';
import { groundScale, paintScale } from './bowl-surface.mjs';
import { BOWL_COURT } from './skate-bowl.mjs';

const half = BOWL_SIZE/2, mid = PAINT_SIZE/2, width = BOWL_SIZE/PAINT_TILE;
const pixels = PAINT_TILE**2, centre = 0x8000;
let axis;
const filled = new Uint8Array(width/2), pinned = new Uint8Array(mid+V1_PAD);

// By symmetry a single quadrant of x indices also gives z by transposition.
// Pin each original centre to its own pixel before filling gaps. This
// resolves rounding ties on diagonal banks. Work one tile row at a time
// so a small patch doesn't need the lookup for the whole bowl.
function prepareAxis(end, until) {
  const row = end/PAINT_TILE - 1;
  if (filled[row]===PAINT_TILE) return true;
  const start = end-PAINT_TILE;
  const table = axis ??= new Uint16Array(half*half);
  // The smallest original y is on the inner diagonal, the largest on
  // the outer axis. Map only centres whose image can fall in this row.
  const lo = Math.floor(start*groundScale(Math.SQRT2*start/PAINT_SCALE));
  const hi = Math.min(mid+V1_PAD,Math.ceil(end*groundScale(end/PAINT_SCALE)));
  for (let y=lo; y<hi; y++) {
    if (pinned[y]) continue;
    pinned[y] = 1;
    for (let x=0; x<=y; x++) {
      const k = paintScale(Math.sqrt((x+.5)**2+(y+.5)**2)/PAINT_SCALE);
      const a = Math.floor((x+.5)*k), b = Math.floor((y+.5)*k);
      table[b*half+a] = x | centre;
      table[a*half+b] = y | centre;
    }
    if (until!=null && (y&3)===0 && performance.now()>=until) return false;
  }
  for (let y=start+filled[row]; y<end; y++) {
    for (let x=0; x<=y; x++) {
      if (table[y*half+x] & centre) continue;
      const inv = groundScale(Math.sqrt((x+.5)**2+(y+.5)**2)/PAINT_SCALE);
      table[y*half+x] = Math.floor((x+.5)*inv);
      table[x*half+y] = Math.floor((y+.5)*inv);
    }
    filled[row]++;
    if (until!=null && (y&3)===0 && performance.now()>=until) return false;
  }
  return true;
}

// Each index packs the original tile ID and its 10-bit pixel offset.
// Old clients need only the centre sample of each original footprint.
// The renderer can yield between rows on a warm join. A decoder without
// a deadline finishes the same table immediately. Never expose half a tile.
export function originalSamples(id, out, centresOnly = false, until) {
  const slot = paintSlot(id);
  const left = (slot%width)*PAINT_TILE-half, top = Math.floor(slot/width)*PAINT_TILE-half;
  // A cold join usually starts on the unchanged court. Its pages can
  // decode immediately, before the first bank page needs the lookup.
  const farX = Math.max(-left,left+PAINT_TILE), farZ = Math.max(-top,top+PAINT_TILE);
  if (farX*farX+farZ*farZ <= (BOWL_COURT*PAINT_SCALE)**2) {
    for (let i=0; i<pixels; i++) out[i] = id*pixels+i;
    return true;
  }
  if (!prepareAxis(Math.max(farX,farZ),until)) return false;
  for (let i=0; i<pixels; i++) {
    const x = left+(i & 31), z = top+(i >> 5);
    const a = x<0 ? -1-x : x, b = z<0 ? -1-z : z;
    const sample = axis[b*half+a];
    if (centresOnly && !(sample & centre)) { out[i] = -1; continue; }
    const col = sample & ~centre, row = axis[a*half+b] & ~centre;
    const u = mid + (x<0 ? -1-col : col), v = mid + (z<0 ? -1-row : row);
    out[i] = keyOf(u,v)*pixels + (v & 31)*PAINT_TILE + (u & 31);
  }
  return true;
}

// Copy exact RGBA, including the spray colours the lens uses for flakes.
export function projectPainting(tiles, map) {
  if (!tiles.size) return;
  const src = [];
  for (const [id, tile] of tiles)
    src[id] = {rev:tile.rev, rgba:new Uint32Array(tile.bytes.buffer)};
  const refs = new Int32Array(pixels), copy = new Uint32Array(pixels);
  for (let id=0; id<PAINT_TILES; id++) {
    originalSamples(id,refs);
    let rev = 0;
    copy.fill(0);
    for (let i=0; i<pixels; i++) {
      const tile = src[refs[i] >> 10];
      if (!tile) continue;
      copy[i] = tile.rgba[refs[i] & 1023];
      rev = Math.max(rev, tile.rev);
    }
    if (rev) map.install(id,{rev,bytes:new Uint8Array(copy.slice().buffer)});
  }
}
