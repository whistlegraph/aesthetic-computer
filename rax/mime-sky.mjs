// 🌌 The MIMEs as stars (2026-12-13, @jeffrey: "when the stars come out in
// rax … can it be the mimes", "which eventually will be explorable outside of
// rax in uni"). Each public MIME (mime.ac: a painting, a tape, a KidLisp, a
// piece, a whistlegraph) is one star. Where it stands comes from its thread
// key alone, so it is the same star for everyone, every night, and never
// moves; a new MIME is a new star. rax draws them on its night sky
// (sky-dome.mjs); uni reads the same catalogue, so the star seen from rax
// is the place a ship flies to.

import { stars as seededStars } from './sky.mjs';

export const MIME_SKY_COUNT = 240;
const SKY_URL = `/api/mime?sky=${MIME_SKY_COUNT}`;
const SKY_HOST = 'https://aesthetic.computer';

// FNV-1a over the key, then a small generator from it: a star's own numbers.
function seedOf(key) {
  let h = 0x811c9dc5;
  for (let i = 0; i < key.length; i++) h = Math.imul(h ^ key.charCodeAt(i), 0x01000193) >>> 0;
  return () => ((h = (Math.imul(h, 1664525) + 1013904223) >>> 0) / 4294967296);
}

// The colour a format wears when its author has none.
const BOARD_INK = {
  'image/png': 0xffe2b8, 'video/mp4': 0xb8d8ff, 'text/x-lisp': 0xd4ffcc,
  'text/javascript': 0xf0c8ff, 'application/zip': 0xb8d8ff, 'text/html': 0xffffff,
};
const inkOf = (c) => (c ? (c.r << 16) | (c.g << 8) | c.b : null);

// One star from one MIME: a unit direction over the upper sky (as the old
// stars stood), a size, a colour, and a distance for uni (where the star
// is a place, between 1200 and 2400 out along the same direction).
export function mimeStar(post, now = Date.now()) {
  const next = seedOf(String(post.code));
  const turn = next() * Math.PI * 2, y = 0.08 + next() * 0.9, flat = Math.sqrt(1 - y * y);
  const days = Math.max(0, (now - Date.parse(post.when || 0)) / 86400000) || 0;
  const fresh = Math.max(0, 1 - days / 30); // (a week-old MIME is still bright; a month-old one is a plain star)
  const talk = Math.min(1, Math.log2(1 + (post.replies || 0)) / 4);
  return {
    key: post.code, code: post.short, name: post.name || null, board: post.board, url: post.url || null,
    when: post.when || null, replies: post.replies || 0,
    x: Math.cos(turn) * flat, y, z: Math.sin(turn) * flat,
    distance: 1200 + next() * 1200,
    size: 5 + 4 * fresh + 4 * talk + next() * 2,
    color: inkOf(post.color) ?? BOARD_INK[post.board] ?? 0xa9b8e6,
    bright: fresh > 0.75 || talk > 0.5,
  };
}

export const mimeStars = (posts, now = Date.now()) => posts.filter((p) => p?.code).map((p) => mimeStar(p, now));

// The sky before the MIMEs arrive, or when they can't: the old seeded stars.
export const placeholderStars = () => seededStars().map((s) => ({ ...s, color: s.bright ? 0xffffff : 0xa9b8e6, distance: 1800 }));

// Fetch the catalogue once per page (aesthetic.computer serves it; rax.ac
// and the Mac app ask it there).
let asked = null;
export function loadMimeSky({ fetch: get = globalThis.fetch, origin = globalThis.location?.hostname } = {}) {
  if (asked) return asked;
  if (typeof get !== 'function') return (asked = Promise.resolve(null));
  const url = /(^|\.)aesthetic\.computer$/.test(origin || '') ? SKY_URL : SKY_HOST + SKY_URL;
  asked = get(url).then((r) => (r.ok ? r.json() : null)).then((j) => (j?.stars?.length ? mimeStars(j.stars) : null)).catch(() => null);
  return asked;
}
