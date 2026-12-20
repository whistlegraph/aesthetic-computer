import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { createRequire } from 'node:module';
import { createHash } from 'node:crypto';
import { resolve } from 'node:path';
import { gzip, gunzip } from 'node:zlib';
import { promisify } from 'node:util';
import { BowlPaint, PAINT_TILES, V1_TILES } from './bowl-paint.mjs';
import { originalSamples, projectPainting } from './bowl-samples.mjs';
import { pageOf, pageTiles, PREVIEW_BYTES, PREVIEW_SIZE, packPage, sampleTile, regionBytes } from './bowl-stream.mjs';

// 🧵 One painting job at a time. Lith has two processors. A page that joins asks for every page of the painting at
// once: four gzip jobs on the pool's four threads with a WebP beside them took both, and the room's clock stood still
// for up to 0.8 s each time (2026-12-20, `held request:bowl-paint:page` with the thread itself idle). In a line the
// same work takes one processor and the clock keeps the other; a job that fails does not stop the line.
let line = Promise.resolve();
export const paintLine = (job) => {
  const run = line.then(job, job);
  line = run.catch(() => {});
  return run;
};
const gz = promisify(gzip),
  zip = (data, options) => paintLine(() => gz(data, options)),
  unzip = promisify(gunzip);
const legacy = 'bowl-paint-v1.json.gz';
const plainText = /^[A-Za-z0-9+/=]*$/; // (base64: nothing JSON would escape)

// Lith installs sharp in system. A standalone room without it can still
// serve the exact same preview grid as gzip, and all authoritative tiles.
let sharp;
async function encodeWebP(pixels) {
  if (!sharp) {
    sharp = createRequire(new URL('../system/package.json', import.meta.url))('sharp');
    sharp.concurrency(1); // (its own threads too: one, for the same reason)
  }
  return paintLine(() => sharp(pixels, {raw:{width:PREVIEW_SIZE, height:PREVIEW_SIZE, channels:4}})
    .webp({quality:85, effort:3}).toBuffer());
}
export class BowlPaintStore {
  constructor(directory, platforms = false) {
    this.file = platforms ? 'platform-paint-v1.json.gz' : 'bowl-paint-v2.json.gz';
    this.directory = directory;
    this.map = new BowlPaint(platforms);
    this.saved = 0;
    this.queue = Promise.resolve();
    this.pages = new Map();
  }
  // An open v1 tab may finish a game before taking the new page. Keep a
  // read-only view for those sockets, sampling only tiles changed since
  // their last frame. Never persist that view or accept it as a patch base.
  flatView() {
    const current = this.map;
    if (this.flat?.map.epoch !== current.epoch) {
      this.flat = new BowlPaintStore();
      this.flat.map.epoch = current.epoch;
    }
    const view = this.flat.map;
    if (view.revision === current.revision) return this.flat;
    const refs = new Int32Array(1024);
    for (const [id,tile] of current.tiles) {
      if (tile.rev <= view.revision) continue;
      originalSamples(id,refs,true);
      const words = new Uint32Array(tile.bytes.buffer);
      for (let i=0; i<refs.length; i++) {
        if (refs[i] < 0) continue;
        const key = refs[i] >> 10;
        let copy = view.tiles.get(key);
        if (!copy) {
          const rgba = new Uint32Array(1024);
          copy = {rev:0, rgba, bytes:new Uint8Array(rgba.buffer)};
          view.tiles.set(key,copy);
        }
        copy.rgba[refs[i] & 1023] = words[i];
        copy.rev = Math.max(copy.rev, tile.rev);
        copy.encoded = null;
      }
    }
    view.revision = current.revision;
    return this.flat;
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
    this.pageInfo ??= [];
    const digests = [];
    for (const page of pages) {
      const [index, revision] = page;
      let cached = this.pageInfo[index];
      if (cached?.revision !== revision || cached.epoch !== this.map.epoch) {
        const raw = regionBytes(this.map.tiles, page);
        if (!raw) continue;
        const hash = createHash('sha256').update(raw).digest('hex');
        cached = this.pageInfo[index] = {revision, epoch:this.map.epoch, hash};
      }
      digests[index] = cached.hash;
    }
    return this.plan.digests = digests;
  }
  // An older browser copy can predate even the checkpoint. Offer a few
  // cutoffs from the current tile stamps, without keeping past paintings.
  // Each choice at least doubles the number of tiles. Even if every option
  // is requested, together they cover less than two full pages of data.
  offer() {
    const pages = this.manifest(), digests = this.digests();
    if (this.plan.offer) return this.plan.offer;
    const patches = [];
    for (const [index] of pages) {
      if (!digests?.[index]) continue;
      const cached = this.pageInfo[index];
      if (!cached.options) {
        const versions = pageTiles[index].map(id => this.map.tiles.get(id)?.rev)
          .filter(Boolean).sort((a,b) => b-a);
        cached.options = [];
        cached.bases = new Map();
        // Keep equal revisions together. Fall back to the whole region
        // when fewer than a tenth of its tiles could be reused.
        for (let n=1; n*10 <= versions.length*9;) {
          const since = versions[n];
          if (since === versions[n-1]) { n++; continue; }
          cached.options.push([since, n]);
          cached.bases.set(since, {count:n});
          n *= 2;
        }
      }
      if (cached.options.length) patches[index] = cached.options;
    }
    return this.plan.offer = {pages, digests, patches, washes:this.map.wash?.recent};
  }
  // The wire format is identical for the usual base and the older
  // cutoffs. The latter are accepted only if the server offered them.
  page(index, requested, since = 0) {
    const base = this.pages.get(index), epoch = this.map.epoch;
    const offeredBase = this.plan?.groups[index]?.[3];
    let source = base;
    if (since && (base?.epoch !== epoch || base.revision !== since)) {
      const cached = this.pageInfo?.[index];
      source = cached?.epoch === epoch && cached.bases?.get(since);
      if (!source) return null;
    }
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
    const cached = since ? source.patch : base?.full || base;
    if (cached?.revision === revision && cached.epoch === epoch && cached.bytes) return cached;
    const page = { revision, epoch, count:tiles.length, bytes:zip(packPage(tiles), { level: 3 }) };
    if (since) {
      // An edit during a transfer can enlarge a particular patch. Keep
      // only the advertised sizes in the cache for older clients.
      if (source === base || source.count === tiles.length) source.patch = page;
    }
    // A cold visitor needs the complete current page. Keep the checkpoint
    // available to simultaneous returners who can use the smaller patch.
    else if (offeredBase && base?.digest && !base.bytes) base.full = page;
    else {
      if (base?.revision === revision && base.digest && base.epoch === epoch) page.digest = base.digest;
      if (offeredBase) this.plan = null;
      this.pages.set(index, page);
    }
    page.bytes.catch(() => {
      if (since && source.patch === page) source.patch = null;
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
    let disk, importing = false;
    try {
      disk = await readFile(this.path);
    } catch (e) {
      if (e.code !== 'ENOENT') throw e;
      if (this.map.square) return;
      try {
        disk = await readFile(resolve(this.directory, legacy));
      } catch (error) {
        if (error.code === 'ENOENT') return;
        throw error;
      }
      importing = true;
    }
    const rows = JSON.parse(await unzip(disk, { maxOutputLength: 12 << 20 }));
    // Decode separately so even a shutdown after a failed read can
    // never checkpoint a partial painting over the original.
    const source = new BowlPaint(this.map.square);
    const limit = importing ? V1_TILES : PAINT_TILES;
    if (
      !Array.isArray(rows) ||
      rows.length > limit ||
      !rows.every(row => Array.isArray(row) && row[0] < limit && !source.tiles.has(row[0]) && source.apply(row))
    )
      throw Error('Invalid bowl paint checkpoint');
    if (importing) {
      projectPainting(source.tiles, this.map);
      // Save even an empty import. Later scrubs must never resurrect v1.
      // The independent v1 file remains untouched for recovery.
      this.saved = -1;
      await this.save();
    } else for (const [id,tile] of source.tiles) this.map.install(id,tile);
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
  // 🧊 A checkpoint used to encode every tile changed since the last one in a single piece, after a turn of the game's
  // loop, where it held the thread 75–157 ms whenever a wave washed the painting (2026-12-19, by the server's own stop
  // records). The changed tiles are now encoded a few milliseconds at a time with the loop turning between, and the
  // snapshot after it only gathers what is ready. A tile changed meanwhile is encoded by the snapshot, as before.
  async encodeSpread(budget = 3) {
    let began = performance.now();
    for (const id of [...this.map.tiles.keys()]) {
      const tile = this.map.tiles.get(id);
      if (!tile || tile.encoded) continue;
      this.map.packet(id);
      if (performance.now() - began < budget) continue;
      await new Promise(resolve => setImmediate(resolve));
      began = performance.now();
    }
  }
  // The checkpoint's text, the same JSON as before ([[id, rev, text], …]), written into one buffer. A tile's text is
  // base64, which needs no escaping, so its row is copied in and not written out as JSON again (megabytes, each time).
  // A row that is anything else (a page's own text may carry spaces) is written by JSON, and marked so only once.
  rows() {
    const parts = [];
    let size = 2;
    for (const id of this.map.tiles.keys()) {
      const [, rev, text] = this.map.packet(id), tile = this.map.tiles.get(id);
      if (tile.plain !== text && tile.odd !== text) {
        if (plainText.test(text)) tile.plain = text;
        else tile.odd = text;
      }
      const head = (parts.length ? ',' : '') + (tile.plain === text ? '[' + id + ',' + rev + ',"' : JSON.stringify([id, rev, text]));
      const body = tile.plain === text ? text : '', tail = tile.plain === text ? '"]' : '';
      parts.push(head, body, tail);
      size += head.length + body.length + tail.length;
    }
    const out = Buffer.allocUnsafe(size);
    let at = out.write('[', 0, 'latin1');
    for (const part of parts) if (part) at += out.write(part, at, 'latin1');
    out.write(']', at, 'latin1');
    return out;
  }
  // Joiners and the disk checkpoint share one gzip job per map revision.
  snapshot() {
    const revision = this.map.revision;
    if (this.cached?.revision === revision) return this.cached;
    const bytes = zip(this.rows(), { level: 3 });
    bytes.catch(() => { if (this.cached?.bytes === bytes) this.cached = null; });
    return this.cached = { revision, bytes };
  }
  save() {
    if (!this.path || this.saved === this.map.revision) return this.queue;
    const write = async () => {
      if (this.saved === this.map.revision) return;
      await this.encodeSpread();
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
