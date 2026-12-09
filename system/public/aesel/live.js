// Aesel's pages reload themselves when a deploy changes them, so an edit that
// lands on main shows in an open tab seconds after lith takes it.
// /api/version long-polls until the deployed commit moves (any AC deploy);
// the page only reloads if a file it loaded from aesel.app was modified after
// it was served, so a visitor reading along is left alone through the rest.
(() => {
  if (location.hostname !== 'aesel.app') return;
  const api = 'https://aesthetic.computer/api/version';
  const head = (url) => fetch(url, { method: 'HEAD', cache: 'no-store' });
  const wait = (ms) => new Promise((r) => setTimeout(r, ms));
  const shown = () => document.hidden && new Promise((r) => document.addEventListener('visibilitychange', r, { once: true }));
  let served; // the server's clock when this page loaded

  // Every same-origin file this page has loaded, the page itself first.
  const files = () => {
    const urls = new Set([location.href.split('#')[0]]);
    for (const { name } of performance.getEntriesByType('resource')) {
      const u = new URL(name);
      if (u.origin === location.origin) urls.add(u.href.split('#')[0]);
    }
    return [...urls];
  };

  // Caddy sends no Cache-Control, so the browser may hold a CSS or JS file on
  // its own guess and a plain reload would keep it. Fetching each changed file
  // with cache: 'reload' first puts the new bytes in the cache.
  const changed = async () => {
    const stamps = await Promise.all(files().map(async (url) => {
      const modified = Date.parse((await head(url).catch(() => null))?.headers.get('last-modified'));
      return modified > served ? url : null;
    }));
    const urls = stamps.filter(Boolean);
    await Promise.all(urls.map((url) => fetch(url, { cache: 'reload' }).catch(() => {})));
    return urls.length > 0;
  };

  const watch = async () => {
    let deployed = null;
    for (;;) {
      await shown();
      try {
        const r = await fetch(deployed ? `${api}?current=${deployed}` : api, { cache: 'no-store' });
        const now = (await r.json()).deployed;
        if (!now || now === 'unknown') throw new Error('no deployed commit');
        if (deployed && now !== deployed && await changed()) return location.reload();
        deployed = now;
      } catch { await wait(5000); }
    }
  };

  head(location.href).then((r) => {
    served = Date.parse(r.headers.get('date'));
    if (served) watch();
  }).catch(() => {});
})();
