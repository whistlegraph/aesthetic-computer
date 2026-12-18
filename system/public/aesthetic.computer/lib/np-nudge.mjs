// A drag changes a preview. Calculate from the score at pointer-down so
// coalesced events, overshoot and reversing direction all give the same mark.
// All coordinates here are in painting pixels, including scaled-down canvases.
const freeze = Object.freeze;
const clamp = (n, min, max) => Math.max(min, Math.min(max, n));
const originalScore = new WeakMap();

// The editor keeps the accepted painting and preview in a shared texture.
// A new preview must never override a pending refresh of both layers.
export function refreshNPPreview(buffer) {
  if (buffer.dirty === "all" || buffer.dirty?.both) return;
  buffer.dirty = { x: 0, y: 0, width: buffer.width, height: buffer.height, preview: true };
}

export function nudgePoint(point, stage, painting) {
  return {
    x: Math.floor((point.x - stage.x) * painting.width / stage.w),
    y: Math.floor((point.y - stage.y) * painting.height / stage.h),
  };
}

export function nudgeProposal(score, from, to, { width, height }, turn = 0) {
  const dx = Math.round(to.x - from.x), dy = Math.round(to.y - from.y);
  if (!dx && !dy) return score;
  const x = n => clamp(n, 0, width - 1), y = n => clamp(n, 0, height - 1);
  const { kind, brush } = score;
  const params = brush.parameters;
  const move = (p, amount = 1) => freeze({ ...p,
    x: x(p.x + Math.round(dx * amount)), y: y(p.y + Math.round(dy * amount)) });
  const adjusted = (changes, mode, point) => freeze({ ...score, ...changes,
    nudge: freeze({ mode, turn, dx, dy, ...point }) });
  const parameters = (changes, mode, point) => adjusted({
    brush: freeze({ ...brush, parameters: freeze({ ...params, ...changes }) }),
  }, mode, point);

  if (params.address) {
    const p = move(params);
    return parameters(p, "place", { x: p.x, y: p.y });
  }
  switch (kind) {
    case "line": {
      // Alternate the ends as in Classic. Preserve the freehand path between
      // them by giving each intermediate point its share of the displacement.
      const end = turn % 2, last = score.points.length - 1;
      const points = score.points.map((p, i) => move(p, end ? i / last : 1 - i / last));
      return adjusted({ points: freeze(points) }, end ? "end" : "start", points[end * last]);
    }
    case "triangle":
    case "dark-window": {
      const key = kind === "triangle" ? "points" : "windows";
      const points = score[key].slice(), i = turn % points.length;
      points[i] = move(points[i]);
      const fields = { [key]: freeze(points) };
      if (key === "points") fields.brush = freeze({ ...brush,
        params: freeze(points.flatMap(p => [String(p.x), String(p.y)])) });
      return adjusted(fields, key === "points" ? "vertex" : "window",
        { x: points[i].x, y: points[i].y, index: i });
    }
    case "rect":
    case "ellipse": {
      const oval = kind === "ellipse";
      const cx = oval ? score.cx : score.x, cy = oval ? score.cy : score.y;
      if (!(turn % 2)) {
        const p = move({ x: cx, y: cy });
        return adjusted(oval ? { cx: p.x, cy: p.y } : p, "place", p);
      }
      const sx = from.x < cx ? -1 : 1, sy = from.y < cy ? -1 : 1;
      if (oval) {
        const rx = clamp(score.rx + sx * dx, 1, width), ry = clamp(score.ry + sy * dy, 1, height);
        return adjusted({ rx, ry }, "resize", { x: x(cx + sx * rx), y: y(cy + sy * ry) });
      }
      const w = clamp(score.w + sx * dx, 1, width), h = clamp(score.h + sy * dy, 1, height);
      return adjusted({ w, h, brush: freeze({ ...brush, parameters: freeze({ width: w, height: h }) }) },
        "resize", { x: x(cx + w), y: y(cy + h) });
    }
    case "stamp":
    case "aura":
    case "vignette":
    case "wafer": {
      const p = move({ x: score.x, y: score.y });
      return adjusted(p, "place", p);
    }
    case "grid-worm": {
      const cells = score.cells.map(c => freeze({ column: c.column + dx / score.gridSize,
        row: c.row + dy / score.gridSize }));
      return adjusted({ cells: freeze(cells) }, "place");
    }
    case "bits":
      return adjusted({ points: freeze(score.points.map(p => freeze({ ...p, x: p.x + dx, y: p.y + dy }))) }, "place");
    case "shape":
      return adjusted({ points: freeze(score.points.map(([a, b]) => freeze([a + dx, b + dy]))),
        brush: freeze({ ...brush, parameters: freeze({ ...params, x: params.x + dx, y: params.y + dy }) }) }, "place");
    case "breathe":
    case "zoom":
    case "recurse":
    case "quicksand": {
      const p = move({ x: params.x ?? (width - 1) / 2, y: params.y ?? (height - 1) / 2 });
      return parameters(p, "center", p);
    }
    case "mirror": {
      // A focus circle on the source half does nothing. Move the actual
      // reflection axis, leaving at least one pixel on its receiving side.
      const lo = params.direction > 0 && width > 1 ? 1 : 0;
      const hi = params.direction < 0 && width > 1 ? width - 2 : width - 1;
      const axis = clamp(params.axis + dx, lo, hi);
      return parameters({ axis }, "axis", { x: axis, y: y(to.y) });
    }
    case "spin": {
      const cx = (width - 1) / 2, cy = (height - 1) / 2;
      const angle = p => Math.atan2(p.y - cy, p.x - cx);
      const delta = Math.hypot(from.x - cx, from.y - cy) < 2
        ? dx - dy : (angle(to) - angle(from)) * 180 / Math.PI;
      return parameters({ angle: params.angle + params.direction * delta }, "rotate", { x: cx, y: cy });
    }
    case "wipe":
      return adjusted({ offsetX: (score.offsetX || 0) + dx, offsetY: (score.offsetY || 0) + dy }, "place");
    case "blur": case "sharpen": case "rainbow": case "invert": case "contrast":
    case "noise": case "saturate": case "flip": case "turn":
    case "scroll": case "light-bump":
      // AC extension for full-picture filters: position a local window of
      // the effect. The original painting remains the source for every drag.
      return adjusted({}, "focus", { x: x(to.x), y: y(to.y), radius: Math.max(2, Math.round(Math.min(width, height) / 5)) });
    default: {
      // Stamps in motion and accumulated strokes can be translated at paste
      // time. Keep Softy's mask and the walk caches keyed by the first score.
      let offsetX = clamp((score.offsetX || 0) + dx, 1 - width, width - 1);
      let offsetY = clamp((score.offsetY || 0) + dy, 1 - height, height - 1);
      let point;
      if (kind === "softy" || kind === "build" || kind === "banner") {
        // Even a short drag can otherwise push an entire new stroke off
        // the paper when its generated starting point is near a corner.
        const sx = Math.round(score.x), sy = Math.round(score.y);
        point = { x: x(sx + offsetX), y: y(sy + offsetY) };
        offsetX = point.x - sx;
        offsetY = point.y - sy;
      }
      const next = adjusted({ offsetX, offsetY }, "place", point);
      originalScore.set(next, originalScore.get(score) || score);
      return next;
    }
  }
}

export function renderNudged(contract, api, score, frame) {
  if (score.kind === "wipe") return contract.render(api, score, frame);
  const original = originalScore.get(score) || score;
  if (!score.offsetX && !score.offsetY) return contract.render(api, original, frame);
  let { offsetX, offsetY } = score;
  // On a moving sprite the seed position may be nowhere near the frame
  // the user grabbed. Keep its current anchor on the paper when translating.
  const anchor = contract.nudgeAnchor?.(original, frame);
  if (anchor) {
    const { width, height } = original;
    const ax = Math.round(anchor.x), ay = Math.round(anchor.y);
    offsetX = clamp(offsetX, -ax, width - 1 - ax);
    offsetY = clamp(offsetY, -ay, height - 1 - ay);
  }
  const paste = (img, x, y, ...rest) => api.paste(img, x + offsetX, y + offsetY, ...rest);
  return contract.render({ ...api, paste }, original, frame);
}

export function nudgedPixels(contract, score, { width, height, pixels }, full) {
  const focus = score.nudge;
  if (focus?.mode !== "focus" || !full) {
    return contract.applyPixels(new Uint8ClampedArray(pixels), width, height, score.brush.parameters);
  }
  const { x, y, radius } = focus;
  const result = new Uint8ClampedArray(pixels);
  for (let row = Math.max(0, y - radius); row <= Math.min(height - 1, y + radius); row++) {
    const extent = Math.floor(Math.sqrt(radius ** 2 - (row - y) ** 2));
    const left = (row * width + Math.max(0, x - extent)) * 4;
    const right = (row * width + Math.min(width, x + extent + 1)) * 4;
    result.set(full.subarray(left, right), left);
  }
  return result;
}
