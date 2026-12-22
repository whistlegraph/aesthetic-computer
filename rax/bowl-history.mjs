// The checkpoint is for restarting. The film keeps the colours of the surface
// only. No seats, handles, cameras, chat, or controller inputs enter the film.
import { mkdir, link, rename, writeFile, readFile, readdir, rm, stat } from 'node:fs/promises';
import { resolve } from 'node:path';
import { createRequire } from 'node:module';
import { BOWL_SIZE } from './bowl-paint.mjs';
import { bowlAtlas } from './bowl-texture.mjs';
import { paintLine } from './bowl-paint-store.mjs';

const frameName = /^(\d{13})-(sample|before|clear|import)\.webp$/;
const interval = 15000;
const limit = 1024 * 1024 * 1024;
const requireSystem = createRequire(new URL('../system/package.json', import.meta.url));

export class BowlHistory {
  constructor(directory) {
    this.dir = directory && resolve(directory, 'bowl-paint-history');
    this.pending = Promise.resolve();
    this.next = 0;
    this.last = -1;
    this.sweepAt = 0;
  }

  async resume(map) {
    // An unchanged checkpoint is already represented. A first installation
    // with a painted surface starts the film on the next ordinary sample.
    if (!map.tiles.size || (await this.list()).length) this.last = map.revision;
  }

  async list() {
    if (!this.dir) return [];
    const names = await readdir(this.dir).catch(e => { if (e.code === 'ENOENT') return []; throw e; });
    return names.filter(name => frameName.test(name)).sort();
  }

  read(name) {
    if (!this.dir || !frameName.test(name)) return null;
    return readFile(resolve(this.dir,name));
  }

  // Bound ordinary samples. Keep imports, the two sides of each clear and
  // the original full-resolution checkpoints out of the rolling budget.
  async trim(budget = limit) {
    let used = 0;
    const samples = (await this.list()).filter(name => name.endsWith('-sample.webp'));
    for (const name of samples.reverse()) {
      const path = resolve(this.dir,name);
      used += (await stat(path)).size;
      if (used > budget) await rm(path);
    }
  }

  capture(map, kind = 'sample', at = Date.now()) {
    if (!this.dir) return this.pending;
    if (kind === 'sample' && (at < this.next || map.revision === this.last || !map.tiles.size))
      return this.pending;
    const name = at+'-'+kind+'.webp';
    if (!frameName.test(name)) throw Error('Invalid paint frame');
    const revision = map.revision;
    this.last = revision;
    this.next = at + interval;
    // Copy synchronously so even a wave or another stroke during compression
    // cannot tear a frame. Share the compression lane with joining players.
    const pixels = bowlAtlas(map);
    const work = async () => {
      await mkdir(this.dir,{recursive:true, mode:0o700});
      const bytes = await paintLine(async () => {
        const sharp = requireSystem('sharp');
        sharp.concurrency(1);
        return sharp(pixels,{raw:{width:BOWL_SIZE,height:BOWL_SIZE,channels:4}})
          .resize(BOWL_SIZE/2).flip().webp({quality:88, effort:2, alphaQuality:90}).toBuffer();
      });
      const path = resolve(this.dir,name);
      await writeFile(path+'.tmp',bytes,{mode:0o600});
      await rename(path+'.tmp',path);
      if (at >= this.sweepAt) {
        this.sweepAt = at + 3600000;
        await this.trim();
      }
    };
    const saved = this.pending.then(work);
    this.pending = saved.catch(() => { if (this.last === revision) this.last = -1; });
    return saved;
  }

  // Queued saves atomically replace the checkpoint. A hard link to the
  // previous inode survives the empty replacement and costs no extra copy.
  async preserve(store, at) {
    if (!this.dir || !store.map.tiles.size) return;
    const folder = resolve(this.dir,'originals');
    await mkdir(folder,{recursive:true,mode:0o700});
    await store.save();
    const path = resolve(folder,at+'-'+store.file);
    await link(store.path,path);
  }
}
