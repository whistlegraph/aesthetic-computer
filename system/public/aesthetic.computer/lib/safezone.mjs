// Safezone, 26.12.31
// Where a piece can draw and be seen whole. A frame's edges can sit under a
// phone's status bar or home indicator, and its bottom corners under the
// rounded corners of a window (the Mac app). All numbers are picture pixels.

const { ceil, max, sqrt } = Math;

// How far in from the side a row must start to clear a corner of radius `r`,
// when the row's far edge is `depth` pixels from the rounded edge.
export function cut(r, depth) {
  if (!r || depth >= r) return 0;
  const reach = r - max(0, depth);
  return ceil(r - sqrt(r * r - reach * reach));
}

// The insets of a frame: `top`, `right`, `bottom`, `left` are bars over its
// edges, and `corner` the radius of its rounded bottom corners.
export function zone({ width = 0, height = 0, top = 0, right = 0, bottom = 0, left = 0, corner = 0 }) {
  // A box whose own corners clear the rounded ones: in by the same amount
  // from the bottom and from each side, unless a bar already lifts it higher.
  const lift = max(bottom, ceil(corner * (1 - Math.SQRT1_2))), side = cut(corner, lift);
  const x = max(left, side), far = max(right, side);
  return {
    top, right, bottom, left, corner,
    x, y: top, width: max(0, width - x - far), height: max(0, height - top - lift),
    // The part of the rows `y` to `y + tall - 1` that clears the corners:
    // for a strip that runs along the bottom edge and wants all the room there is.
    row(y, tall = 1) {
      const side = cut(corner, height - (y + tall)), x = max(left, side), far = max(right, side);
      return { x, y, width: max(0, width - x - far), height: tall };
    },
  };
}
