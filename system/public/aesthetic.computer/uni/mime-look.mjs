// 🔭 A close look at a MIME (2026-12-13, @jeffrey: "when we get close to a
// mime lets show its textures / data structures", "something performant").
// Near one star the ship reads what it is: its picture (a painting through
// /api/pixel at 128 pixels, a tape's or piece's poster) and its data (the
// record, and a KidLisp's or piece's source). Only the nearest MIME is
// looked at; its picture is one small RGBA image, handed to the GPU once
// as the frame's BIG texture and drawn from there each frame.
const SIDE = 128;          // the picture's longest side, in texels
const KEEP = 24;           // looks kept, so flying back and forth fetches nothing
const SOURCE_LINES = 12;

const kept = new Map();    // key -> { image, lines, state }

function pictureUrl(star) {
  if (star.board === "image/png" && star.code) return `/api/pixel/${SIDE}x${SIDE}:contain/${encodeURIComponent(star.code)}.png`;
  if (["video/mp4", "application/zip", "text/javascript", "text/x-lisp"].includes(star.board)) return `/api/mime?poster=${encodeURIComponent(star.key)}`;
  return null;
}
function sourceUrl(star) {
  if (star.board === "text/x-lisp" && star.code) return `/api/store-kidlisp?code=${encodeURIComponent(star.code)}`;
  if (star.board === "text/javascript") return `/api/mime?source=${encodeURIComponent(star.key)}`;
  return null;
}

// A picture as RGBA at most SIDE on a side, kept to its shape.
async function picture(url) {
  const response = await fetch(url);
  if (!response.ok) return null;
  const bitmap = await createImageBitmap(await response.blob());
  const fit = SIDE / Math.max(bitmap.width, bitmap.height);
  const width = Math.max(1, Math.round(bitmap.width * fit)), height = Math.max(1, Math.round(bitmap.height * fit));
  const canvas = new OffscreenCanvas(width, height), ctx = canvas.getContext("2d");
  ctx.imageSmoothingEnabled = fit < 1; // (pixels stay pixels when a small painting is drawn up)
  ctx.drawImage(bitmap, 0, 0, width, height);
  bitmap.close?.();
  return { pixels: new Uint8Array(ctx.getImageData(0, 0, width, height).data.buffer), width, height };
}

async function source(url) {
  const response = await fetch(url);
  if (!response.ok) return null;
  const text = response.headers.get("content-type")?.includes("json") ? (await response.json())?.source : await response.text();
  return typeof text === "string" ? text.split("\n").filter(l => l.trim()).slice(0, SOURCE_LINES).map(l => l.length > 44 ? l.slice(0, 43) + "…" : l) : null;
}

// The look at a place: what is known so far, and a fetch begun if none has.
export function lookAt(place) {
  const key = place.star.key;
  let look = kept.get(key);
  if (look) { kept.delete(key); kept.set(key, look); return look; } // (most recent last)
  look = { key, image: null, lines: null, state: "loading", serial: 0 };
  kept.set(key, look);
  if (kept.size > KEEP) kept.delete(kept.keys().next().value);
  const p = pictureUrl(place.star), s = sourceUrl(place.star);
  Promise.all([
    p ? picture(p).catch(() => null) : null,
    s ? source(s).catch(() => null) : null,
  ]).then(([image, lines]) => { look.image = image; look.lines = lines; look.state = "ready"; look.serial++; });
  return look;
}

// The record's own fields, as rows of [name, value].
export function fields(place, look) {
  const star = place.star, rows = [["type", star.board || "?"], ["code", place.name]];
  if (place.by) rows.push(["by", place.by]);
  if (star.when) rows.push(["made", String(star.when).slice(0, 10)]);
  rows.push(["replies", String(star.replies ?? 0)]);
  return rows;
}
