// build-ticker — the build's hash on the status bar, as the same little
// marquee the prompt and Rax draw: it rests on the hash, then how many
// releases went out today, how long ago, who and what scroll through the
// hash's own width, and it comes back to rest.
//
// The marquee and the hash's ink are the site's own code. src/shared/ holds
// system/public/aesthetic.computer/lib/{release-badge,chunky-font}.mjs byte for
// byte (test/build-ticker.test.mjs holds them to that): a release packs aesel/
// alone, so the files ride along instead of being imported across the tree.
// After editing the lib copy, copy both over again.
//
// The marquee thinks in pixels. Here a terminal cell is four of them, so a
// letter steps one cell every 300 ms, about the pace of the pixel badge.
import { createReleaseBadge, hashInk } from "./shared/release-badge.mjs";

export const CELL = 4;
export const TICK_MS = CELL * 75;

// → cells(hash, note, time, dark): one entry per cell of the hash's width,
// each null (blank) or { ch, rgb }. `note` is { hash, date, author, message,
// today }; without one whose hash is the hash shown, the hash stands still.
export function createBuildTicker() {
  const marquee = createReleaseBadge();
  let tint = null, tinted = "";
  return function cells(hash, note, time, dark = true) {
    const width = Array.from(hash).length;
    const out = Array.from({ length: width }, () => null);
    if (tinted !== hash + dark) { tint = hashInk(hash, dark); tinted = hash + dark; }
    marquee(hash, note || null, width * CELL, time, () => CELL, (ch, left, ink, x) => {
      const at = Math.floor(left / CELL);
      if (at < 0 || at >= width) return;
      const rgb = ink ?? tint(x, time);
      out[at] = { ch, rgb: [(rgb >> 16) & 255, (rgb >> 8) & 255, rgb & 255] };
    }, dark);
    return out;
  };
}
