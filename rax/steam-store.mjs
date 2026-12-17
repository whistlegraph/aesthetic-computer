// Steam sends unpublished app URLs to its front page. Test the public store
// without the visitor's cookies, IP or referrer. Never forward a store redirect.
const appId = 5901310;
export const steamStore = 'https://store.steampowered.com/app/' + appId + '/';

export function steamAvailability(request = fetch, now = Date.now) {
  let until = 0, current;
  async function listed() {
    const signal = AbortSignal.timeout(1800);
    const details = await request('https://store.steampowered.com/api/appdetails?appids=' + appId,
      { signal, redirect:'error' });
    if (!details.ok) return false;
    const item = (await details.json())[appId];
    if (item?.success !== true || item.data?.steam_appid !== appId || item.data?.name !== 'raX') return false;
    // Resolve one canonical slug at most. Never follow a redirect to the
    // store homepage, an age prompt or another app.
    const options = { signal, redirect:'manual', headers:{'Accept-Language':'en'} };
    let page = await request(steamStore, options);
    if (page.status >= 300 && page.status < 400) {
      await page.body?.cancel();
      const next = new URL(page.headers.get('location') || '', steamStore);
      if (!next.href.startsWith(steamStore) || !/^[-a-z0-9_]+\/?$/i.test(next.href.slice(steamStore.length))) return false;
      page = await request(next.href,options);
    }
    if (page.status !== 200) {
      await page.body?.cancel();
      return false;
    }
    return /<title>\s*(?:Save [^<]* on )?raX on Steam\s*<\/title>/i.test(await page.text());
  }
  return () => {
    if (!current || now() >= until) {
      until = now() + 180_000;
      current = listed().catch(() => false);
    }
    return current;
  };
}
