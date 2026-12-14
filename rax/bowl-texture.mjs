import { PAINT_SIZE, PAINT_TILE } from './bowl-paint.mjs';

// Fade during the two seconds the incoming breaker fills the bowl.
export function washWeight(source, now = performance.now()) {
  if (!source?.fade) return 0;
  const t = Math.max(0, Math.min(1, (now-source.fade.start)/2000));
  if (t === 1) source.fade = null;
  return 1 - t*t*(3-2*t);
}

// One transparent atlas per viewing camera. A full state replacement may
// delete tiles, including when a spectator walks to another room.
export class BowlUploads {
  source = null;
  generation = -1;
  seen = new Map();
  clear = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  washMix = 0;
  update(source, write, now) {
    // Only the shader weight changes between frames, not the atlas.
    this.washMix = washWeight(source, now);
    const start = source?.fade && this.fade !== source.fade;
    this.fade = source?.fade;
    if (!start && source === this.source && source?.generation === this.generation) return;
    const across = PAINT_SIZE / PAINT_TILE;
    const tile = (id, bytes) =>
      write((id % across) * PAINT_TILE, Math.floor(id / across) * PAINT_TILE, bytes);
    if (source !== this.source || source?.epoch !== this.epoch) {
      for (const id of this.seen.keys()) if (!source?.tiles.has(id)) tile(id, this.clear);
      this.seen.clear();
    }
    for (const [id, entry] of source?.tiles || []) {
      const changed = this.seen.get(id) !== entry.rev;
      if (!changed && !start) continue;
      if (changed) tile(id, entry.bytes);
      if (this.fade) tile(id + across*across, source.beforeWash(id,entry.bytes));
      this.seen.set(id, entry.rev);
    }
    this.source = source;
    this.epoch = source?.epoch;
    this.generation = source?.generation;
  }
}
