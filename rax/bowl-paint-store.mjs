import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { gzip, gunzip } from 'node:zlib';
import { promisify } from 'node:util';
import { BowlPaint } from './bowl-paint.mjs';

const zip = promisify(gzip),
  unzip = promisify(gunzip);
export class BowlPaintStore {
  constructor(directory, platforms = false) {
    this.file = platforms ? 'platform-paint-v1.json.gz' : 'bowl-paint-v1.json.gz';
    this.directory = directory;
    this.map = new BowlPaint(platforms);
    this.saved = 0;
    this.queue = Promise.resolve();
  }
  async load() {
    if (!this.directory) return;
    this.path = resolve(this.directory, this.file);
    let disk;
    try {
      disk = await readFile(this.path);
    } catch (e) {
      if (e.code === 'ENOENT') return;
      throw e;
    }
    const rows = JSON.parse(await unzip(disk, { maxOutputLength: 8 << 20 }));
    if (
      !Array.isArray(rows) ||
      rows.length > 1024 ||
      !rows.every((row) => Array.isArray(row) && this.map.apply(row))
    )
      throw Error('Invalid bowl paint checkpoint');
    this.map.epoch++; // The checkpoint is authoritative, including an intentionally empty roof.
    this.saved = this.map.revision;
  }
  save() {
    if (!this.path || this.saved === this.map.revision) return this.queue;
    const write = async () => {
      if (this.saved === this.map.revision) return;
      const rev = this.map.revision;
      const rows = Array.from(this.map.tiles.keys(), (id) => this.map.packet(id));
      const bytes = await zip(JSON.stringify(rows), { level: 3 });
      await mkdir(this.directory, { recursive: true });
      await writeFile(this.path + '.tmp', bytes);
      await rename(this.path + '.tmp', this.path);
      this.saved = rev;
    };
    this.queue = this.queue.catch(() => {}).then(write);
    return this.queue;
  }
}
