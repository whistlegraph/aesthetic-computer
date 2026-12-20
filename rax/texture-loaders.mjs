// 🖼️ The browser's side of textures.mjs: how a painting, a picture or a
// KidLisp piece is fetched and made into something the card takes
// (lens-host.mjs `texture`). Pictures are shrunk on the way in to fit the
// size asked for, keeping their shape; KidLisp runs in kidlisp-wall.mjs, as
// the world's screens do.
const AC = 'https://aesthetic.computer';

async function picture(url, size) {
  const r = await fetch(url, { signal: AbortSignal.timeout(10000) });
  if (!r.ok) throw Error(`${r.status} for ${url}`);
  const blob = await r.blob();
  const whole = await createImageBitmap(blob);
  const k = Math.min(1, size / Math.max(whole.width, whole.height));
  if (k === 1) return whole;
  const fit = await createImageBitmap(whole, { resizeWidth: Math.max(1, Math.round(whole.width * k)), resizeHeight: Math.max(1, Math.round(whole.height * k)), resizeQuality: 'medium' });
  whole.close();
  return fit;
}

export const loaders = {
  async videotramp(host) {
    const { videotramp } = await import('./roz-tramp.mjs');
    return videotramp(host);
  },
  painting: (code, size) => picture(`${AC}/media/paintings/${encodeURIComponent(code)}.png`, size),
  image: (url, size) => picture(url, size),
  async kidlisp(code, { width, height }) {
    const { kidlispWall } = await import('./kidlisp-wall.mjs');
    // ($roz is kept here, so the videotramp and the wrist run with no request to the store: roz-wallpaper.mjs.)
    const source = code === 'roz' ? (await import('./roz-wallpaper.mjs')).ROZ_SOURCE : null;
    return kidlispWall(code, { width, height, source, logical: Math.max(128, width, height) }); // (the program runs on the texture's own grid, not on 320 across and shrunk: a quarter the work at 160)
  },
};
