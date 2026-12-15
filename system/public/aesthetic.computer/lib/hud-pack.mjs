// Screen pixels, measured from the top left. Anchors claim their footprint first.
// Movable UI uses place or reserve. Neither records a box when no space remains.
function intersects(a, b, gap = 0) {
  return a.x < b.x + b.w + gap && b.x < a.x + a.w + gap &&
    a.y < b.y + b.h + gap && b.y < a.y + a.h + gap;
}

function valid(r) {
  return r && r.w > 0 && r.h > 0 && Number.isFinite(r.w) && Number.isFinite(r.h) &&
    Number.isFinite(r.x) && Number.isFinite(r.y);
}

export function createPack(width, height, { safeX = 4, safeY = 4, gap = 2, reach = 0.65 } = {}) {
  const taken = [];
  const inset = { safeX, safeY };
  const pack = {
    taken,
    // Projected strokes stay at their source. Suppress any that cross the UI.
    clear(rect, { avoid, spacing = gap } = {}) {
      return valid(rect) && !taken.some(r => intersects(rect, r, spacing)) &&
        !avoid?.some(r => intersects(rect, r, spacing));
    },
    // A fixed obstacle can extend offscreen (a fingertip, for example).
    claim(id, rect, guide, piece) {
      if (!valid(rect)) return null;
      const region = { id, x: rect.x, y: rect.y, w: rect.w, h: rect.h };
      if (guide) region.guide = guide;
      if (piece) region.piece = piece;
      taken.push(region);
      return rect;
    },
    // Keep the original anchor if possible, otherwise take the closest free slot.
    place(id, rect, { avoid, spacing = gap, bounds = inset } = {}) {
      const regions = avoid?.length ? taken.concat(avoid) : taken;
      const at = placeMarker(width, height, rect, regions, spacing, bounds);
      return at && pack.claim(id, { ...at, id });
    },
    // Prefer a column at tl/tr/bl/br or the centre of the top/bottom edge.
    // Only obstacle edges can open a new column. Never step outside the viewport.
    reserve(id, corner, w, h, preferredY) {
      const bottom = corner[0] === 'b', side = corner[1];
      const maxX = width - safeX - w, maxY = height - safeY - h;
      if (!(w > 0 && h > 0 && maxX >= safeX && maxY >= safeY)) return null;
      const x = side === 'l' ? safeX : side === 'r' ? maxX :
        Math.max(safeX, Math.min(maxX, Math.round((width - w) / 2)));
      const y = preferredY ?? (bottom ? maxY : safeY);
      const desired = { id, x, y: Math.max(safeY, Math.min(maxY, y)), w, h };
      const column = x => {
        const rect = { ...desired, x };
        // Each step clears at least one more obstacle.
        for (let n = 0; n <= taken.length; n++) {
          const other = taken.find(t => intersects(rect, t, gap));
          if (!other) return rect;
          rect.y = bottom ? Math.floor(other.y - gap - h) : Math.ceil(other.y + other.h + gap);
          if (rect.y < safeY || rect.y > maxY ||
              (bottom ? rect.y < height * (1 - reach) : rect.y + h > height * reach)) return null;
        }
        return null;
      };
      let at = column(x);
      if (!at && side !== 'c') {
        const xs = taken.map(t => side === 'l' ? Math.ceil(t.x + t.w + gap) : Math.floor(t.x - gap - w))
          .filter(n => n >= safeX && n <= maxX).sort((a,b) => Math.abs(a-x) - Math.abs(b-x));
        for (const next of xs) {
          const slot = column(next);
          if (slot && (!at || Math.abs(slot.y - desired.y) < Math.abs(at.y - desired.y))) at = slot;
          if (at?.y === desired.y) break;
        }
      }
      return at ? pack.claim(id, at) : pack.place(id, desired);
    },
    overlaps() {
      const out = [];
      for (let i = 0; i < taken.length; i++)
        for (let j = i + 1; j < taken.length; j++)
          if (intersects(taken[i], taken[j])) out.push([taken[i].id, taken[j].id]);
      return out;
    },
  };
  return pack;
}

// The outer insets and the clearance between neighbours are independent.
// Standalone markers keep the historical one-gap margin.
export function placeMarker(width, height, rect, regions, gap = 2, { safeX = gap, safeY = gap } = {}) {
  if (!valid(rect)) return null;
  const maxX = width - rect.w - safeX, maxY = height - rect.h - safeY;
  if (!(maxX >= safeX && maxY >= safeY)) return null;
  const x0 = Math.max(safeX, Math.min(maxX, rect.x)), y0 = Math.max(safeY, Math.min(maxY, rect.y));
  const candidate = { ...rect, x: x0, y: y0 };
  const fits = (x, y) => {
    candidate.x = x;
    candidate.y = y;
    return !regions.some(r => intersects(candidate, r, gap));
  };
  if (fits(x0, y0)) return candidate;
  const xs = new Set([safeX, x0, maxX]), ys = new Set([safeY, y0, maxY]);
  for (const r of regions) {
    xs.add(Math.floor(r.x - gap - rect.w)); xs.add(Math.ceil(r.x + r.w + gap));
    ys.add(Math.floor(r.y - gap - rect.h)); ys.add(Math.ceil(r.y + r.h + gap));
  }
  let best = null, distance = Infinity;
  for (const x of xs) for (const y of ys) {
    if (x < safeX || y < safeY || x > maxX || y > maxY) continue;
    const d = (x - x0) ** 2 + (y - y0) ** 2;
    if (d < distance && fits(x, y)) { distance = d; best = { ...candidate }; }
  }
  return best;
}
