// Bits, 23.03.14.13.46
// A simple confetti / speck`ing brush.
// (Created for testing `resize` and adding spatial navigation to the
//  nopaint system api)

/* #region ✅ TODO 
  - [] ...
  + Done
  - [x] Finalize bits api so it can move to `rect`.
  - [x] Clean up the api so it's replicable across other brushes.
  - [x] Make basic colored speck functionality.
  - [x] Make it work with a resized painting.
#endregion */

// 🎨 Paint (Executes every display frame)
function paint({
  system: sys,
  colon,
  pen,
  page,
  screen,
  api,
  num: { randIntRange: rr },
}) {
  if (pen?.drawing) {
    // 📳 Shakey bits!
    if (colon[0] === "shake") sys.nopaint.translate(api, rr(-1, 1), rr(-1, 1));
    const bit = sampleBit(sys.nopaint.brush, rr);

    // Render to the painting.
    page(sys.painting)
      .ink()
      .box(bit.x, bit.y, bit.size, "fill*center")
      .page(screen); // Add colored bits to the painting.

    sys.nopaint.present(api); // Display the painting on the screen.
  }
}

// 📚 Library (Useful functions used throughout the piece)
export const system = "nopaint";
export { paint };

// A single seeded gesture for No Paint. The interactive shake option moves
// the camera and is intentionally outside the proposal contract.
export const nopaintProposal = Object.freeze({
  version: 1, slug: "bits", label: "Bits", compatible: true,
  generate({ base, width, height, random }) {
    const integer = (low, high) => low + Math.floor(random() * (high - low + 1));
    const points = [];
    const path = base.points.slice(0, 5);
    for (let i = 1; i < path.length; i++) {
      const a = path[i - 1], b = path[i];
      for (let j = 0; j < 24; j++) {
        const bit = sampleBit({ x: a.x + (b.x - a.x) * j / 24, y: a.y + (b.y - a.y) * j / 24 }, integer);
        points.push(Object.freeze({
          x: Math.max(0, Math.min(width - 1, Math.round(bit.x))),
          y: Math.max(0, Math.min(height - 1, Math.round(bit.y))), size: bit.size,
          color: Object.freeze([integer(0, 255), integer(0, 255), integer(0, 255), 192]),
        }));
      }
    }
    return Object.freeze({ ...base, kind: "bits", points: Object.freeze(points),
      brush: Object.freeze({ slug: "bits", params: Object.freeze([]), colon: Object.freeze([]),
        parameters: Object.freeze({ count: points.length, scatter: 8 }) }) });
  },
  render({ ink }, score, frame) {
    const end = Math.min(score.points.length, frame + 1);
    for (let i = 0; i < end; i++) {
      const bit = score.points[i];
      ink(bit.color).box(bit.x, bit.y, bit.size, "fill*center");
    }
  },
});

function sampleBit(brush, rr) {
  const size = rr(1, 3);
  return { size, x: brush.x + rr(-8, 8), y: brush.y + rr(-8, 8) };
}
