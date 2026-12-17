import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { createRequire } from 'node:module';
import { createHash } from 'node:crypto';
import { resolve } from 'node:path';
import { gzip, gunzip } from 'node:zlib';
import { promisify } from 'node:util';
import { BowlPaint, PAINT_TILES } from './bowl-paint.mjs';
import { pageOf, pageTiles, PREVIEW_BYTES, PREVIEW_SIZE, packPage, sampleTile, regionBytes } from './bowl-stream.mjs';

const zip = promisify(gzip),
  unzip = promisify(gunzip);
// Lith installs sharp in system. A standalone room without it can still
// serve the exact same preview grid as gzip, and all authoritative tiles.
let sharp;
async function encodeWebP(pixels) {
  sharp ??= createRequire(new URL('../system/package.json', import.meta.url))('sharp');
  return sharp(pixels, {raw:{width:PREVIEW_SIZE, height:PREVIEW_SIZE, channels:4}})
    .webp({quality:85, effort:3}).toBuffer();
}
export class BowlPaintStore {
  constructor(directory, platforms = false) {
    this.file = platforms ? 'platform-paint-v1.json.gz' : 'bowl-paint-v1.json.gz';
    this.directory = directory;
    this.map = new BowlPaint(platforms);
    this.saved = 0;
    this.queue = Promise.resolve();
    this.pages = new Map();
  }
  // Every modification gets a new room revision. Within one epoch the
  // maximum revision of a group therefore versions all of its pixels.
  manifest() {
    if (this.plan?.revision === this.map.revision) return this.plan.pages;
    const groups = [];
    for (const [id, tile] of this.map.tiles) {
      const index = pageOf(id);
      const row = groups[index] ??= [index, 0, 0];
      row[1] = Math.max(row[1], tile.rev);
      row[2]++;
    }
    // A browser that already holds this region can usually fetch just
    // the marks since then. Never chain patches. If more than a quarter changes,
    // the next full page becomes the new base.
    const pages = groups.filter(Boolean);
    for (const row of pages) {
      const [index, revision, count] = row, base = this.pages.get(index);
      if (base?.epoch !== this.map.epoch || base.revision >= revision) continue;
      let dirty = 0;
      for (const id of pageTiles[index])
        if (this.map.tiles.get(id)?.rev > base.revision) dirty++;
      if (dirty * 4 <= count) {
        row.push(base.revision, base.count, dirty);
        // A page saved by a previous process can also be a patch base.
        if (base.digest) row.push(base.digest);
      }
    }
    this.plan = { revision: this.map.revision, groups, pages };
    return this.plan.pages;
  }
  // Cache one hash per page. A new arrival after a stroke rehashes just
  // the affected regions. Ordinary simulation ticks do no extra work.
  digests() {
    const pages = this.manifest();
    if (this.plan.digests) return this.plan.digests;
    this.hashes ??= [];
    const digests = [];
    for (const page of pages) {
      const [index, revision] = page;
      let cached = this.hashes[index];
      if (cached?.revision !== revision || cached.epoch !== this.map.epoch) {
        const raw = regionBytes(this.map.tiles, page);
        if (!raw) continue;
        const hash = createHash('sha256').update(raw).digest('hex');
        cached = this.hashes[index] = {revision, epoch:this.map.epoch, hash};
      }
      digests[index] = cached.hash;
    }
    return this.plan.digests = digests;
  }
  // Keep at most one compressed base and one cumulative patch per
  // region. Old clients can still request a self-contained current page.
  page(index, requested, since = 0) {
    const base = this.pages.get(index), epoch = this.map.epoch;
    const offeredBase = this.plan?.groups[index]?.[3];
    if (since && (base?.epoch !== epoch || base.revision !== since)) return null;
    if (!since && offeredBase && offeredBase === requested && base?.epoch === epoch &&
        base.revision === requested && base.bytes) return base;
    const tiles = [];
    let revision = 0;
    for (const id of pageTiles[index] || []) {
      const tile = this.map.tiles.get(id);
      if (tile?.rev > since) {
        tiles.push([id, tile]);
        revision = Math.max(revision, tile.rev);
      }
    }
    if (!tiles.length) return null;
    const cached = since ? base.patch : base?.full || base;
    if (cached?.revision === revision && cached.epoch === epoch && cached.bytes) return cached;
    const page = { revision, epoch, count:tiles.length, bytes:zip(packPage(tiles), { level: 3 }) };
    if (since) base.patch = page;
    // A cold visitor needs the complete current page. Keep the checkpoint
    // available to simultaneous returners who can use the smaller patch.
    else if (offeredBase && base?.digest && !base.bytes) base.full = page;
    else {
      if (base?.revision === revision && base.digest && base.epoch === epoch) page.digest = base.digest;
      if (offeredBase) this.plan = null;
      this.pages.set(index, page);
    }
    page.bytes.catch(() => {
      if (since && base.patch === page) base.patch = null;
      if (base?.full === page) base.full = null;
      if (this.pages.get(index) === page) {
        this.pages.delete(index);
        this.plan = null;
      }
    });
    return page;
  }
  preview(webp = false) {
    const { revision, epoch } = this.map;
    const key = webp ? 'webp' : 'overview';
    if (this[key]?.revision === revision) return this[key];
    if (this.samples?.epoch !== epoch)
      this.samples = { epoch, pixels: new Uint8Array(PREVIEW_BYTES), versions: [] };
    const { pixels, versions } = this.samples;
    for (const [id, tile] of this.map.tiles) {
      if (versions[id] === tile.rev) continue;
      sampleTile(tile.bytes, pixels, id);
      versions[id] = tile.rev;
    }
    // Both encoders work off-thread while new marks can change the grid.
    const bytes = webp ? encodeWebP(pixels.slice()) : zip(pixels.slice(), { level: 3 });
    bytes.catch(() => { if (this[key]?.bytes === bytes) this[key] = null; });
    return this[key] = { revision, bytes };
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
    const rows = JSON.parse(await unzip(disk, { maxOutputLength: 12 << 20 }));
    if (
      !Array.isArray(rows) ||
      rows.length > PAINT_TILES ||
      !rows.every((row) => Array.isArray(row) && this.map.apply(row))
    )
      throw Error('Invalid bowl paint checkpoint');
    this.map.epoch++; // The checkpoint is authoritative, including an intentionally empty roof.
    this.saved = this.map.revision;
    if (!this.map.square) {
      // All clients might verify the checkpoint without requesting a page.
      // Keep its revision available for the first edit, without compressing
      // the entire painting or keeping a second copy of its pixels.
      const digests = this.digests();
      for (const [index, revision, count] of this.manifest())
        this.pages.set(index, {revision, count, epoch:this.map.epoch, digest:digests[index]});
    }
  }
  // Joiners and the disk checkpoint share one gzip job per map revision.
  snapshot() {
    const revision = this.map.revision;
    if (this.cached?.revision === revision) return this.cached;
    const rows = Array.from(this.map.tiles.keys(), id => this.map.packet(id));
    const bytes = zip(JSON.stringify(rows), { level: 3 });
    bytes.catch(() => { if (this.cached?.bytes === bytes) this.cached = null; });
    return this.cached = { revision, bytes };
  }
  save() {
    if (!this.path || this.saved === this.map.revision) return this.queue;
    const write = async () => {
      if (this.saved === this.map.revision) return;
      const { revision, bytes } = this.snapshot();
      const compressed = await bytes;
      await mkdir(this.directory, { recursive: true });
      await writeFile(this.path + '.tmp', compressed);
      await rename(this.path + '.tmp', this.path);
      this.saved = revision;
    };
    this.queue = this.queue.catch(() => {}).then(write);
    return this.queue;
  }
}
