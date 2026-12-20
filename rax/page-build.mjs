import { createHash } from 'node:crypto';
import { watch } from 'node:fs';
import { readFile, stat } from 'node:fs/promises';
import { resolve } from 'node:path';

export const contentStamp = bytes => createHash('sha256').update(bytes).digest('hex').slice(0, 20);

// Watch the directories because both deploy paths can rename a new marker
// over the old one. Never announce the individual files as a tarball unpacks.
// The regular health check still covers development and missed events.
export function watchReleases(root, changed) {
  let timer;
  const watchers = [];
  for (const [dir, marker] of [[root, '.served'], [resolve(root, '../system/public'), '.commit-ref']]) {
    try {
      const watcher = watch(dir, { persistent: false }, (_, name) => {
        if (name !== marker) return;
        clearTimeout(timer);
        timer = setTimeout(changed, 75);
        timer.unref();
      });
      watcher.on('error', () => watcher.close());
      watchers.push(watcher);
    } catch { /* Standalone servers may have no site directory or filesystem notifications. */ }
  }
  return () => {
    clearTimeout(timer);
    for (const watcher of watchers) watcher.close();
  };
}

// 🏃 A page's refresh waits for a break in a game (server.mjs releaseWindow).
// It waits for a break in walking too: a body that gave input in the last
// three seconds is not at one, so a refresh no longer cuts a jump or a run of
// notes short, and releases that land while people keep moving are taken
// together at the first pause. A minute after the release arrived the refresh
// waits no longer, so a room that never stands still is still brought up to date.
// `updateAt`: when this release was announced (0: none since this process began).
// `inputs`: when each seated body last gave input.
export const HOLD_MOVE_MS = 3000, HOLD_MOST_MS = 60000;
export function movingThroughRelease(now, updateAt, inputs) {
  if (!(updateAt > 0) || now - updateAt >= HOLD_MOST_MS) return false;
  for (const at of inputs) if (now - at < HOLD_MOVE_MS) return true;
  return false;
}

// Deploys may unpack identical files again. Timestamps tell us when to
// recheck a file, but only different bytes should restart a player's page.
export function pageBuild(root, assets, now = Date.now, liveModules = []) {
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
  return async (fresh = false) => {
    // A release marker may land in the middle of an ordinary health scan.
    if (fresh && scanning) await scanning.catch(() => {});
    if (scanning) return scanning;
    if (!fresh && snapshot && now() < next) return snapshot;
    scanning = Promise.all(files.map(stamp)).then(entries => {
      const served = entries.filter(Boolean);
      // The standalone manual is also directly addressable as a module.
      const all = served.filter(([name]) => name !== 'manual.mjs');
      const build = contentStamp(JSON.stringify(all));
      const stamps = Object.fromEntries(served.filter(([name]) => name));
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
