import { PAINT_SIZE, PAINT_TILE, BOWL_SIZE, paintSlot } from './bowl-paint.mjs';

// Fade during the two seconds the incoming breaker fills the bowl.
export function washWeight(source, now = performance.now()) {
  if (!source?.fade) return 0;
  const t = Math.max(0, Math.min(1, (now-source.fade.start)/2000));
  if (t === 1) source.fade = null;
  return 1 - t*t*(3-2*t);
}

const JOIN_TILES = 256;

// One transparent atlas per viewing camera. A full state replacement may
// delete tiles, including when a spectator walks to another room.
export class BowlUploads {
  constructor(walkway = false, scrub = null) {
    this.scrub = scrub;
    this.walkway = walkway;
  }
  source = null;
  generation = -1;
  seen = new Map();
  clear = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  washMix = 0;
  upper = false;
  update(source, write, now) {
    // Only the shader weight changes between frames, not the atlas.
    const weight = washWeight(source, now);
    const start = source?.fade && this.fade !== source.fade;
    this.fade = source?.fade;
    const replace = source !== this.source;
    // The old image is already resident. Switch which half holds the new
    // colour and reuse the old half as the start of the fade.
    if (replace) this.upper = false;
    else if (start && this.walkway) this.upper = !this.upper;
    this.washMix = this.upper ? 1 - weight : weight;
    if (!start && source === this.source && source?.generation === this.generation) return;
    const progressive = this.walkway && !this.fade && (!replace || !this.seen.size);
    const size = this.walkway ? BOWL_SIZE : PAINT_SIZE;
    const across = size / PAINT_TILE;
    const tile = (id, bytes, offset = 0) => {
      const slot = this.walkway ? paintSlot(id) : id;
      write((slot % across) * PAINT_TILE, Math.floor(slot / across) * PAINT_TILE + offset, bytes);
    };
    if (this.scrub && !source?.tiles.size && this.seen.size > JOIN_TILES) {
      // A complete scrub needs both halves blank, including on the next wave.
      this.scrub();
      this.seen.clear();
      this.upper = this.washed = false;
      this.washMix = 0;
    } else if (replace || source?.epoch !== this.epoch) {
      for (const id of this.seen.keys()) if (!source?.tiles.has(id)) {
        tile(id, this.clear);
        if (this.walkway && this.washed) tile(id, this.clear, size);
        this.seen.delete(id);
      }
      if (replace) this.seen.clear();
    }
    let added = 0;
    for (const [id, entry] of source?.tiles || []) {
      const last = this.seen.get(id);
      // Pace only new tiles in a bulk restore. Edits to visible tiles and
      // local predictions (negative revisions) still arrive immediately.
      if (progressive && !last && entry.rev > 0 && ++added > JOIN_TILES) continue;
      const changed = !last || last.rev !== entry.rev || last.bytes !== entry.bytes;
      if (!changed && !start) continue;
      if (changed || this.walkway) tile(id, entry.bytes, this.upper ? size : 0);
      if (this.fade) {
        this.washed = true;
        const before = source.beforeWash(id,entry.bytes);
        if (!this.walkway || !start || last?.bytes !== before || (changed && before === entry.bytes))
          tile(id, before, this.upper ? 0 : size);
      }
      this.seen.set(id, {rev:entry.rev, bytes:entry.bytes});
    }
    this.source = source;
    this.epoch = source?.epoch;
    this.generation = added > JOIN_TILES ? -1 : source?.generation;
  }
}
