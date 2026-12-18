// One confirmed copy of each region. Read them in a single transaction
// while the socket connects. Only the server's offer can make one visible.
import { BowlPaint, PAINT_TILE, V1_TILES } from './bowl-paint.mjs';
import { projectPainting } from './bowl-samples.mjs';
import { differentBoot, pageOf, PAGE_COUNT, PAGE_TILES } from './bowl-stream.mjs';

const lifetime = 86400000;
const tileBytes = PAINT_TILE * PAINT_TILE * 4;

// Check both the directory and the pixels. A damaged record is a cache
// miss for this region alone. Never store preview or predicted tiles.
function checksum(index, version, tiles) {
  if (!(tiles instanceof Map) || !tiles.size || tiles.size > PAGE_TILES) return;
  let sum = 2166136261, latest = 0;
  for (const [id, tile] of tiles) {
    const {rev, bytes} = tile || {};
    if (!Number.isInteger(id) || pageOf(id) !== index || !Number.isSafeInteger(rev) || rev <= 0 ||
        !(bytes instanceof Uint8Array) || bytes.buffer.byteLength !== tileBytes || bytes.byteLength !== tileBytes) return;
    latest = Math.max(latest, rev);
    sum = Math.imul(sum ^ id, 16777619);
    sum = Math.imul(sum ^ rev, 16777619);
    sum = Math.imul(sum ^ Math.floor(rev / 2 ** 32), 16777619);
    const words = new Uint32Array(bytes.buffer);
    for (let i = 0; i < words.length; i++) sum = Math.imul(sum ^ words[i], 16777619);
  }
  if (latest === version) return sum;
}

export function regionCache(saved, save) {
  const pages = new Map();
  let changed = false;
  return {
    restarting(base) {
      return saved?.expires > Date.now() && saved.pages instanceof Map && differentBoot(saved.base, base);
    },
    // A different boot or a missed wave needs the server's pixel digest.
    // Exact same-boot hits go through the cheaper read below.
    candidate(base, [index, version, count]) {
      if (!(saved?.expires > Date.now()) || !(saved.pages instanceof Map)) return;
      if (saved.base !== base && !differentBoot(saved.base, base)) return;
      const row = saved.pages.get(index);
      if (row?.version > version || (saved.base === base && row?.version === version)) return;
      if (row?.tiles instanceof Map && row.tiles.size <= count) return row.tiles;
    },
    read(base, [index, version, count, since, oldCount]) {
      if (saved?.base !== base || !(saved.expires > Date.now()) || !(saved.pages instanceof Map)) return;
      const row = saved.pages.get(index);
      if (!row) return;
      const exact = row.version === version && row.tiles?.size === count;
      // A newer cached copy of the same base also accepts a cumulative
      // patch. The ordinary tile merge keeps the newest revision.
      if (!exact && !(since && row.version >= since && row.version < version &&
          row.tiles?.size >= oldCount && row.tiles.size <= count)) return;
      if (!Number.isInteger(row.sum) || row.sum !== checksum(index, row.version, row.tiles)) return;
      if (exact) pages.set(index, row);
      return row;
    },
    write([index, version, count], tiles) {
      if (tiles.size !== count || !Number.isInteger(index) || index < 0 || index >= PAGE_COUNT) return;
      const sum = checksum(index, version, tiles);
      if (sum === undefined) return;
      pages.set(index, {version, tiles, sum});
      changed = true;
    },
    commit(base) {
      if (changed) save({base, pages, expires:Date.now() + lifetime, layout:2});
    },
  };
}

// Before the first v2 connection, the old IndexedDB pixels can do the
// same one-time conversion as the room. The original boot address stays
// attached so no converted region can appear without a fresh SHA check.
export function surfaceCache(record) {
  if (record?.layout === 2) return record;
  if (record?.layout != null || !(record?.expires > Date.now()) || !(record.pages instanceof Map)) return;
  const old = new Map();
  for (const [index, row] of record.pages) {
    if (!Number.isInteger(row?.sum) || row.sum !== checksum(index,row.version,row.tiles)) continue;
    for (const [id,tile] of row.tiles) if (id < V1_TILES) old.set(id,tile);
  }
  if (!old.size) return;
  const map = new BowlPaint(), pages = new Map();
  projectPainting(old,map);
  for (const [id, tile] of map.tiles) {
    const index = pageOf(id);
    if (!pages.has(index)) pages.set(index,{version:0,tiles:new Map()});
    const row = pages.get(index);
    row.version = Math.max(row.version,tile.rev);
    row.tiles.set(id,tile);
  }
  return {base:record.base, expires:record.expires, pages, layout:2};
}

function result(request) {
  return new Promise((resolve, reject) => {
    request.onerror = reject;
    request.onsuccess = () => resolve(request.result);
  });
}

export async function preloadBowl() {
  try {
    const open = indexedDB.open('rax-bowl', 1);
    open.onupgradeneeded = () => open.result.createObjectStore('paint');
    const db = await result(open);
    db.onversionchange = () => db.close();
    const saved = await result(db.transaction('paint').objectStore('paint').get('last'));
    return regionCache(surfaceCache(saved), record => {
      try {
        const tx = db.transaction('paint', 'readwrite');
        tx.objectStore('paint').put(record, 'last');
        // Dispatch before the acknowledgement can trigger a reload.
        tx.commit?.();
      } catch { /* Storage can also be revoked mid-transfer. */ }
    });
  } catch { return null; } // Some browsers deny storage to embedded games.
}
