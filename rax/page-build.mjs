import { createHash } from 'node:crypto';
import { readFile, stat } from 'node:fs/promises';
import { resolve } from 'node:path';
import { liveModules } from './release-follow.mjs';

export const contentStamp = bytes => createHash('sha256').update(bytes).digest('hex').slice(0, 20);

// Deploys may unpack identical files again. Timestamps tell us when to
// recheck a file, but only different bytes should restart a player's page.
export function pageBuild(root, assets, now = Date.now) {
  const files = [...assets].filter(([path]) => path === '/' || path.endsWith('.mjs'))
    .map(([path, [file]]) => [path.slice(1), resolve(root, file)])
    .sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0);
  const cache = new Map();
  async function stamp([name, file]) {
    try {
      const { mtimeMs, ctimeMs, size, ino } = await stat(file);
      const tag = [mtimeMs, ctimeMs, size, ino].join(':');
      if (cache.get(file)?.tag !== tag) {
        cache.set(file, { tag, hash: contentStamp(await readFile(file)) });
      }
      return [name, cache.get(file).hash];
    } catch (error) {
      if (error.code !== 'ENOENT' || !name) throw error;
      cache.delete(file);
      return null;
    }
  }

  // Health polls, voice requests and the document share one scan.
  let snapshot, scanning, next = 0;
  return async () => {
    if (scanning) return scanning;
    if (snapshot && now() < next) return snapshot;
    scanning = Promise.all(files.map(stamp)).then(entries => {
      const all = entries.filter(Boolean);
      const build = contentStamp(JSON.stringify(all));
      const stamps = Object.fromEntries(all.filter(([name]) => name));
      next = now() + 1000;
      // The document and every dependency outside the replaceable set must match.
      const base = contentStamp(JSON.stringify(all.filter(([name]) => !liveModules.includes(name))));
      const modules = Object.fromEntries(all.filter(([name]) => liveModules.includes(name)));
      snapshot = { build, stamps, live: { base, modules } };
      return snapshot;
    }).finally(() => { scanning = null; });
    return scanning;
  };
}
