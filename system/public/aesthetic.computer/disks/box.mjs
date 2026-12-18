// box, 25.09.16.22.26 
// Draw rectangles with brush gestures, fade colors, modes, and thickness

// TODO: Support robotics / turtlization.
// TODO: Support tab sharing.
// TODO: Support noise based and image based textures and kidlisp textures.
// TODO: Brushes should have a 'color coded' word top level and there
//       should be a Bauhaus like cateogorical method across AC pieces.

function boot({ gpuFrame, system }) {
  // The recorder supports solid RGBA boxes. Gradient fills need graph's
  // per-pixel interpolation and stay on the software path.
  const color = system.nopaint.color;
  if (gpuFrame && Array.isArray(color) && color.every(Number.isFinite)) {
    gpuFrame.paints = true;
    gpuFrame.probe();
  }
}

function overlay({ ink, color, mark }) {
  if (mark) return ink(color).box(mark);
}

function lift({ ink, color, mark }) {
  if (!mark) return false;
  ink(color).box(mark);
  return true;
}

function meta() {
  return {
    title: "Box",
    desc: "Draw rectangles with brush gestures.",
    controls: "drag from one corner to the opposite corner to draw a rectangle; release to bake",
    params: "color (e.g. red, blue, fade:red-blue, or r,g,b[,a])",
    example: "box red",
  };
}

// Machine-readable proposal contract beside the real Box brush. No Paint 3
// imports this module instead of maintaining a separate rectangle imitation.
const nopaintProposal = Object.freeze({
  version: 1,
  slug: "rect",
  label: "Box",
  compatible: true,
  parameters: Object.freeze({
    color: Object.freeze({ type: "rgba", alpha: [24, 192] }),
    rectangle: Object.freeze({ type: "box" }),
  }),
  generate({ base }) {
    return Object.freeze({
      ...base,
      kind: "rect",
      brush: Object.freeze({
        slug: "box",
        params: Object.freeze(base.color.map(String)),
        colon: Object.freeze([]),
        parameters: Object.freeze({ width: base.w, height: base.h }),
      }),
    });
  },
  render({ ink }, score, frame) {
    const drift = Math.round(Math.sin(frame / 24) * score.drift);
    ink(score.color).box(score.x + drift, score.y - drift, score.w, score.h);
  },
});

export { boot, overlay, lift, meta, nopaintProposal };
