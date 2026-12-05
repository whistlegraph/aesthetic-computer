import { PAINT_SIZE, PAINT_TILE } from './bowl-paint.mjs';

// One transparent atlas per viewing camera. A full state replacement may
// delete tiles, including when a spectator walks to another room.
export class BowlUploads {
  source = null;
  generation = -1;
  seen = new Map();
  clear = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  update(source, write) {
    if (source === this.source && source?.generation === this.generation) return;
    const across = PAINT_SIZE / PAINT_TILE;
    const tile = (id, bytes) =>
      write((id % across) * PAINT_TILE, Math.floor(id / across) * PAINT_TILE, bytes);
    if (source !== this.source || source?.epoch !== this.epoch) {
      for (const id of this.seen.keys()) if (!source?.tiles.has(id)) tile(id, this.clear);
      this.seen.clear();
    }
    for (const [id, entry] of source?.tiles || []) {
      if (this.seen.get(id) === entry.rev) continue;
      tile(id, entry.bytes);
      this.seen.set(id, entry.rev);
    }
    this.source = source;
    this.epoch = source?.epoch;
    this.generation = source?.generation;
  }
}
