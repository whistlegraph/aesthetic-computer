// 🌌 The MIMEs as places in uni (2026-12-13, @jeffrey: "which eventually will
// be explorable outside of rax in uni"). rax/mime-sky.mjs gives each public
// MIME a direction (the star rax sees at night) and a distance; here that
// star stands at that distance from Rax, scaled to the chart, so a ship can
// fly out to one, read whose it is, and open it.
import { rax } from "./flight.mjs";
import { loadMimeSky } from "../../../../rax/mime-sky.mjs";

// mime-sky's distances run 1200–2400; at this scale a MIME is 30–60u out:
// half a minute's cruise, a few seconds' boost.
export const SCALE = 1 / 40;
export const REACH = 1.6;  // how near a MIME the ship opens it, in chart units
export const NAMED = 22;   // how near before its name shows on the sky

// One place from one star: where it stands in the chart, how big it glows,
// and where it goes when opened (its AC address, else its link).
export function placeOf(star) {
  const d = star.distance * SCALE;
  const at = [rax.position[0] + star.x * d, rax.position[1] + star.y * d, rax.position[2] + star.z * d];
  return { star, at, radius: 0.12 + star.size * 0.022, color: [star.color >> 16, (star.color >> 8) & 255, star.color & 255],
    name: star.code ? sigil(star) + star.code : star.key, by: star.name || null, address: addressOf(star) };
}

// The sigil a MIME's code is written with: $ KidLisp, # a painting, ! a tape.
function sigil(star) {
  return { "text/x-lisp": "$", "image/png": "#", "video/mp4": "!", "application/zip": "!" }[star.board] || "";
}
// Where opening it goes, as the prompt would take it: $code, painting~#code,
// !code, a piece by its handle path; otherwise the link as it is.
export function addressOf(star) {
  const url = star.url || "";
  const m = url.match(/^https:\/\/aesthetic\.computer\/(.+)$/);
  if (!m) return url || null;
  const word = decodeURIComponent(m[1]);
  return word.startsWith("#") ? "painting~" + word : word; // (a bare #code would be read as the page's own fragment)
}

export const places = { list: [] };
let started = false;
export function loadPlaces() {
  if (started) return;
  started = true;
  loadMimeSky().then(stars => { if (stars) places.list = stars.map(placeOf); });
}

// The nearest MIME to a point, and its range.
export function nearest(position, list = places.list) {
  let best = null, range = Infinity;
  for (const p of list) {
    const r = Math.hypot(p.at[0] - position[0], p.at[1] - position[1], p.at[2] - position[2]);
    if (r < range) { range = r; best = p; }
  }
  return best ? { place: best, range } : null;
}
