// 📦 A place for everything on the screen, and nothing on anything else.
// Each frame the view makes one of these and every part of the interface
// that stands at an edge asks it for room before it draws: `reserve` gives
// a rectangle of the size asked for, in the corner asked for, that touches
// nothing given out before it (a `gap` apart at the least); `claim` writes
// down a rectangle a part has already taken for itself. What is asked for
// first sits nearest its corner; the next stands clear of it, away from the
// edge (up from the bottom, down from the top), and in the next column
// inward when a corner's column is full. Rectangles are in the picture's own
// pixels, x from the left and y from the top.
// (`reach`: how far from its own edge a part may stand before the next column is tried: 0.65 of the screen, or all of a small region of its own.)
export function createPack(width, height, { safeX = 4, safeY = 4, gap = 2, reach = 0.65 } = {}) {
  const taken = [];
  const hits = (r) => taken.find((t) => r.x < t.x + t.w + gap && t.x < r.x + r.w + gap && r.y < t.y + t.h + gap && t.y < r.y + r.h + gap);
  const pack = {
    taken,
    claim(id, rect, guide, piece) {
      if (rect) {
        const region = { id, x: rect.x, y: rect.y, w: rect.w, h: rect.h };
        if (guide) region.guide = guide;
        if (piece) region.piece = piece;
        taken.push(region);
      }
      return rect;
    },
    // corner: 'tl' 'tr' 'bl' 'br', or 'tc' 'bc' for the middle of the top or bottom edge.
    reserve(id, corner, w, h) {
      const bottom = corner[0] === 'b', side = corner[1];
      const xAt = (column) => side === 'l' ? safeX + column : side === 'r' ? width - safeX - w - column : Math.round((width - w) / 2) + column;
      let column = 0, rect = null;
      for (let tries = 0; tries < 12; tries++) {
        let y = bottom ? height - safeY - h : safeY;
        rect = { id, x: xAt(column), y, w, h };
        for (let other = hits(rect), n = 0; other && n < 64; other = hits(rect), n++)
          rect.y = y = bottom ? other.y - gap - h : other.y + other.h + gap;
        // Within the half of the screen its edge is on, it stands; past that, the next column inward.
        if (!hits(rect) && (bottom ? rect.y >= height * (1 - reach) : rect.y + h <= height * reach)) break;
        const blocker = hits({ ...rect, y: bottom ? height - safeY - h : safeY }) || rect;
        column += (blocker.w || w) + gap;
      }
      taken.push(rect);
      return rect;
    },
    // Any two parts that share pixels: [idA, idB]. Empty when the screen is in order.
    overlaps() {
      const out = [];
      for (let i = 0; i < taken.length; i++)
        for (let j = i + 1; j < taken.length; j++) {
          const a = taken[i], b = taken[j];
          if (a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h) out.push([a.id, b.id]);
        }
      return out;
    },
  };
  return pack;
}

// Nearest free top-left position for the entire marker, including its label.
export function placeMarker(width, height, rect, regions, gap = 2) {
  const maxX = width - rect.w - gap, maxY = height - rect.h - gap;
  if (maxX < gap || maxY < gap) return null;
  const x0 = Math.max(gap, Math.min(maxX, rect.x)), y0 = Math.max(gap, Math.min(maxY, rect.y));
  const fits = (x, y) => !regions.some(r => x < r.x + r.w + gap && r.x < x + rect.w + gap &&
    y < r.y + r.h + gap && r.y < y + rect.h + gap);
  if (fits(x0, y0)) return { ...rect, x: x0, y: y0 };
  const xs = new Set([gap, x0, maxX]), ys = new Set([gap, y0, maxY]);
  for (const r of regions) {
    xs.add(Math.floor(r.x - gap - rect.w)); xs.add(Math.ceil(r.x + r.w + gap));
    ys.add(Math.floor(r.y - gap - rect.h)); ys.add(Math.ceil(r.y + r.h + gap));
  }
  let best = null, distance = Infinity;
  for (const x of xs) for (const y of ys) {
    if (x < gap || y < gap || x > maxX || y > maxY) continue;
    const d = (x - x0) ** 2 + (y - y0) ** 2;
    if (d < distance && fits(x, y)) { distance = d; best = { ...rect, x, y }; }
  }
  return best;
}
