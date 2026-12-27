// These are stateless readers of the world. The simulation and everything
// they import stay pinned to the process (checked in live-pages.test.mjs).
import { readFile, stat } from 'node:fs/promises';
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { contentStamp } from './page-build.mjs';

// A catalog edit is applied without restarting the server. Keep the
// vault mount, operator tools and score authorities off that hot path.
const serverOnly = new Set(['server','room','match','scores','fair-play','competitive-view',
  'court-review','rail-room','drift-room','scheme-handoff','rejoin',
  'agent-lane','ask-fleet','aesel-queue','ask-runner','ask-audio']);
const browserModule = name => typeof name === 'string' && /^([a-z0-9-]+\/)*[a-z0-9-]+$/.test(name) &&
  !name.startsWith('private/') && !name.startsWith('bin/') && !serverOnly.has(name);

export function livePages(root, warn = console.warn) {
  function page(file, valid) {
    const path = resolve(root, file);
    let tag, loading, candidate, good;
    async function check() {
      const { mtimeMs, ctimeMs, size, ino } = await stat(path);
      const next = [mtimeMs, ctimeMs, size, ino].join(':');
      if (next === tag) return;
      const hash = contentStamp(await readFile(path));
      tag = next;
      // Only new bytes create an ESM instance. A broken edit keeps serving
      // the last successful version until a different file arrives.
      const module = await import(pathToFileURL(path).href + '?v=' + hash);
      if (!valid(module)) throw Error('Missing page exports');
      candidate = module;
    }
    return async render => {
      try {
        loading ??= check().finally(() => { loading = null; });
        await loading;
        if (candidate) {
          const result = render(candidate);
          good = candidate;
          return result;
        }
      } catch {
        candidate = null;
        warn('[rax] cannot update ' + file);
      }
      if (good) {
        try { return render(good); } catch {}
      }
      return null;
    };
  }
  // File names never come from the request.
  return {
    modules: page('browser-modules.mjs', m => Array.isArray(m.browserModules) &&
      ['client','view','release-catalog','release-notice'].every(name => m.browserModules.includes(name)) &&
      m.browserModules.every(browserModule) &&
      Array.isArray(m.liveModules) && m.liveModules.every(file => file.endsWith('.mjs') &&
        m.browserModules.includes(file.slice(0,-4)))),
    manual: page('manual.mjs', m => Array.isArray(m.manual?.sections) && typeof m.renderManual === 'function'),
    map: page('map.mjs', m => typeof m.peopleNow === 'function' && typeof m.worldMap === 'function'),
    scene: page('native-scene.mjs', m => typeof m.nativeScene === 'function'),
    live: page('native-live.mjs', m => typeof m.nativeLive === 'function'),
  };
}
