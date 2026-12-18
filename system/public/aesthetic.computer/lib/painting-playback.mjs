// Reconstruct one saved step without expanding the whole recording into frames.
export function paintingFrame(api, piece, index) {
  const layers = piece.layers;
  let start = Math.max(0, Math.min(index, layers.length - 1));
  const end = start;
  while (start > 0 && layers[start].pixels.mode !== "composite") start--;
  const base = layers[start].pixels;
  if (base.mode !== "composite") return piece.composite;
  const frame = { width: base.width, height: base.height, pixels: base.data };
  if (start === end) return frame;
  frame.pixels = new Uint8ClampedArray(base.data);
  try {
    api.page(frame);
    for (let i = start + 1; i <= end; i++) {
      const pixels = layers[i].pixels;
      if (!pixels.width || !pixels.height) continue;
      api.paste({ width: pixels.width, height: pixels.height, pixels: pixels.data }, pixels.x, pixels.y);
      api.flatten();
    }
    return frame;
  } finally { api.page(api.screen); }
}

// The older PNG/ZIP format saves no image for undo or redo. Resolve those
// steps once, in chronological order. A seek then needs no history mutation
// or pixel copies, even when it crosses an abandoned redo branch.
export function recordingHistory(record, limit = Infinity, frame) {
  const history = [];
  let cursor = -1;
  for (const step of record) {
    const label = (step.label || "").replaceAll("~", " ");
    if (step.painting) {
      history.length = ++cursor;
      history.push(step.painting);
      if (history.length > limit) {
        history.shift();
        cursor--;
      }
    } else if (label === "no" && cursor > 0) cursor--;
    else if (label === "yes" && cursor + 1 < history.length) cursor++;
    if (cursor >= 0) frame?.(label, history[cursor]);
  }
  return { history, cursor };
}

export function recordingFrames(record, finalPainting) {
  const frames = [];
  recordingHistory(record, Infinity, (label, painting) => frames.push({ label, painting }));
  if (frames.length && finalPainting) frames.at(-1).painting = finalPainting;
  return frames;
}
