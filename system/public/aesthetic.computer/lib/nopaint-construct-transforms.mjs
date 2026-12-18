// Deterministic pixel transforms recovered from the Construct-era No Paint export.
// Evidence: nopaint.art/data.json event sheets named by each `source.sheet` value.
// The export's plugin/action ids are retained in source notes where their implementation
// is not present in the event sheet; those contracts are honestly labelled reconstructed.

const clampByte = value => Math.max(0, Math.min(255, Math.round(value)));
const freeze = value => Object.freeze(value);
const pixelIndex = (x, y, width) => (y * width + x) * 4;
const copyPixel = (source, target, fromX, fromY, toX, toY, width) => {
  const from = pixelIndex(fromX, fromY, width), to = pixelIndex(toX, toY, width);
  for (let channel = 0; channel < 4; channel += 1) target[to + channel] = source[from + channel];
};
const mapPixels = (pixels, callback) => {
  const output = new Uint8ClampedArray(pixels);
  for (let index = 0; index < output.length; index += 4) callback(output, index);
  return output;
};
const wrapped = (value, size) => ((value % size) + size) % size;

function contract(slug, label, fidelity, evidence, defaults, applyPixels) {
  return freeze({
    version: 1, slug, label, compatible: true, kind: "pixel-transform", fidelity,
    source: freeze({ file: "/nopaint.art/data.json", sheet: label, ...evidence }),
    generate({ random, width, height, base }) {
      const parameters = freeze(defaults({ random, width, height }));
      return freeze({ ...base, kind: slug, transform: slug, brush: freeze({
        slug, params: freeze([]), colon: freeze([]), parameters,
      }) });
    },
    applyPixels,
  });
}

export const mirrorTransform = contract("mirror", "Mirror", "event-sheet-exact",
  { variables: freeze(["position", "direction"]), renderFunction: "MirrorRender", pixelAction: 180 },
  ({ random, width }) => {
    // Leave a receiving column on the reflected side of the axis.
    const position = random(), direction = random() < .5 ? -1 : 1;
    const axis = width < 2 ? 0 : Math.floor(position * (width - 1)) + (direction > 0 ? 1 : 0);
    return { axis, direction };
  },
  (pixels, width, height, { axis, direction }) => {
    const output = new Uint8ClampedArray(pixels);
    for (let y = 0; y < height; y += 1) for (let x = 0; x < width; x += 1) {
      const reflected = Math.max(0, Math.min(width - 1, 2 * axis - x));
      if ((direction < 0 && x > axis) || (direction >= 0 && x < axis)) copyPixel(pixels, output, reflected, y, x, y, width);
    }
    return output;
  });

export const flipTransform = contract("flip", "Flip", "event-sheet-exact",
  { variables: freeze(["vertically", "sound"]), pixelAction: 193, timerSeconds: 1 },
  ({ random }) => ({ vertically: random() < .5 }),
  (pixels, width, height, { vertically }) => {
    const output = new Uint8ClampedArray(pixels.length);
    for (let y = 0; y < height; y += 1) for (let x = 0; x < width; x += 1)
      copyPixel(pixels, output, x, y, vertically ? x : width - 1 - x, vertically ? height - 1 - y : y, width);
    return output;
  });

export const invertTransform = contract("invert", "Invert", "event-sheet-exact",
  { variables: freeze(["inverted"]), audio: freeze(["invert - on", "invert - off"]) },
  () => ({ inverted: true }),
  pixels => mapPixels(pixels, (output, index) => {
    output[index] = 255 - output[index]; output[index + 1] = 255 - output[index + 1]; output[index + 2] = 255 - output[index + 2];
  }));

export const saturateTransform = contract("saturate", "Saturate", "event-sheet-equivalent",
  { variables: freeze(["saturateShift", "direction"]), timerTagExpression: 397 },
  ({ random }) => ({ shift: .1 + random() * .4, direction: random() < .5 ? -1 : 1 }),
  (pixels, width, height, { shift, direction }) => mapPixels(pixels, (output, index) => {
    const r = output[index], g = output[index + 1], b = output[index + 2];
    const gray = .2126 * r + .7152 * g + .0722 * b, amount = direction * shift;
    output[index] = clampByte(gray + (r - gray) * (1 + amount));
    output[index + 1] = clampByte(gray + (g - gray) * (1 + amount));
    output[index + 2] = clampByte(gray + (b - gray) * (1 + amount));
  }));

export const contrastTransform = contract("contrast", "Contrast", "event-sheet-equivalent",
  { variables: freeze(["contrastShift", "direction"]), timerTagExpression: 238 },
  ({ random }) => ({ shift: .1 + random() * .4, direction: random() < .5 ? -1 : 1 }),
  (pixels, width, height, { shift, direction }) => mapPixels(pixels, (output, index) => {
    const factor = 1 + direction * shift;
    for (let channel = 0; channel < 3; channel += 1) output[index + channel] = clampByte((output[index + channel] - 128) * factor + 128);
  }));

export const scrollTransform = contract("scroll", "Scroll", "event-sheet-equivalent",
  { variables: freeze(["gap", "horizontal"]), renderFunction: "ScrollRender", pixelAction: 179 },
  ({ random, width, height }) => {
    const horizontal = random() < .5, n = random(), size = horizontal ? width : height;
    const gap = (n < .5 ? -1 : 1) * (1 << Math.floor((n * 2 % 1) * 5));
    return { horizontal, gap, offset: 1 + Math.floor(n * Math.max(1, size - 1)) };
  },
  (pixels, width, height, { horizontal, offset }) => {
    const output = new Uint8ClampedArray(pixels.length);
    const stride = horizontal ? width * 4 : pixels.length;
    const shift = horizontal ? wrapped(offset, width) * 4 : wrapped(offset, height) * width * 4;
    for (let first = 0; first < pixels.length; first += stride) {
      const split = first + stride - shift;
      output.set(pixels.subarray(first, split), first + shift);
      output.set(pixels.subarray(split, first + stride), first);
    }
    return output;
  });

function centeredSample(pixels, width, height, scale, rotation = 0, { x: cx = (width - 1) / 2, y: cy = (height - 1) / 2 } = {}) {
  const output = new Uint8ClampedArray(pixels.length);
  const source = new Uint32Array(pixels.buffer, pixels.byteOffset, width * height);
  const dest = new Uint32Array(output.buffer);
  const cosine = Math.cos(rotation) / scale, sine = Math.sin(rotation) / scale;
  for (let y = 0; y < height; y += 1) {
    const left = cx - cx * cosine + (y - cy) * sine;
    const top = cy + cx * sine + (y - cy) * cosine;
    for (let x = 0; x < width; x += 1) {
      const sx = Math.round(left + x * cosine), sy = Math.round(top - x * sine);
      if (sx >= 0 && sx < width && sy >= 0 && sy < height) dest[y * width + x] = source[sy * width + sx];
    }
  }
  return output;
}

export const zoomTransform = contract("zoom", "Zoom", "event-sheet-equivalent",
  { variables: freeze(["zoomMax", "zoomLevel", "zoomIn", "x", "y"]), audio: freeze(["zoom - in", "zoom - out"]) },
  ({ random }) => ({ zoomIn: random() < .5, level: 1 + Math.floor(random() * 4) }),
  (pixels, width, height, params) => {
    const { zoomIn, level } = params;
    return centeredSample(pixels, width, height, params.scale ?? (zoomIn ? 1 + level / 8 : 1 / (1 + level / 8)), 0, params);
  });

export const recurseTransform = contract("recurse", "Recurse", "event-sheet-equivalent",
  { variables: freeze(["zoomLevel", "zoomDivision", "zoomOut", "x", "y"]), pixelAction: 258 },
  ({ random }) => ({ zoomOut: random() < .5, division: 2 + Math.floor(random() * 9) }),
  (pixels, width, height, params) => {
    const { zoomOut, division } = params;
    return centeredSample(pixels, width, height, params.scale ?? (zoomOut ? 1 - 1 / division : 1 + 1 / division), 0, params);
  });

export const spinTransform = contract("spin", "Spin", "event-sheet-equivalent",
  { variables: freeze(["direction", "spinAngle"]), audio: freeze(["spin - theme"]) },
  ({ random }) => {
    const direction = random() < .5 ? -1 : 1, speed = 1 + Math.floor(random() * 3);
    return { direction, angle: speed, speed };
  },
  (pixels, width, height, { direction, angle }) => centeredSample(pixels, width, height, 1, direction * angle * Math.PI / 180));

export const turnTransform = contract("turn", "Turn", "event-sheet-equivalent",
  { variables: freeze(["rotation", "direction"]), notes: 4 },
  ({ random }) => ({ direction: random() < .5 ? -1 : 1, quarterTurns: 1 }),
  (pixels, width, height, { direction, quarterTurns }) => centeredSample(pixels, width, height, 1, direction * quarterTurns * Math.PI / 2));

export const sharpenTransform = contract("sharpen", "Sharpen", "reconstructed-plugin-equivalent",
  { variables: freeze(["shift", "direction"]), pluginActions: freeze([152, 60]), limitation: "C3 plugin kernels are numeric-only in export; uses the standard 3x3 sharpen kernel." },
  ({ random }) => ({ amount: .25 + random() * .75 }),
  (pixels, width, height, { amount }) => {
    const output = new Uint8ClampedArray(pixels);
    for (let y = 1; y < height - 1; y += 1) for (let x = 1; x < width - 1; x += 1) for (let channel = 0; channel < 3; channel += 1) {
      const index = pixelIndex(x, y, width) + channel;
      const neighbours = pixels[index - 4] + pixels[index + 4] + pixels[index - width * 4] + pixels[index + width * 4];
      output[index] = clampByte(pixels[index] * (1 + 4 * amount) - neighbours * amount);
    }
    return output;
  });

// Construct samples a square from a 256-pixel painting, cuts the edges
// into sand, then spins that sprite. Keep the sand stable across previews.
const sandSizes = freeze([64, 96, 128, 196]);
export const quicksandTransform = contract("quicksand", "Quicksand", "reconstructed-plugin-equivalent",
  { variables: freeze(["swirlAmount", "swirlDirection", "size", "radius"]), sizes: sandSizes,
    pixelActions: freeze([129, 130]), limitation: "The swirl shader is reconstructed. The cutoffs and grain come from the buffer script." },
  ({ random, width, height }) => {
    const amount = .2 + random() * .8, direction = random() < .5 ? -1 : 1;
    const size = sandSizes[Math.floor(random() * sandSizes.length)];
    return { amount, direction, size, radius: Math.max(3, size * Math.min(width, height) / 512),
      x: Math.floor(random() * width), y: Math.floor(random() * height) };
  },
  (pixels, width, height, { amount, direction, x: cx = width / 2, y: cy = height / 2, radius }) => {
    // Old recorded parameters addressed the entire picture.
    const local = radius !== undefined;
    if (!local) radius = Math.hypot(width / 2, height / 2);
    const output = local ? new Uint8ClampedArray(pixels) : new Uint8ClampedArray(pixels.length);
    const outer = radius * .9, inner = radius * .6;
    const left = local ? Math.max(0, Math.ceil(cx - outer)) : 0;
    const right = local ? Math.min(width - 1, Math.floor(cx + outer)) : width - 1;
    const top = local ? Math.max(0, Math.ceil(cy - outer)) : 0;
    const bottom = local ? Math.min(height - 1, Math.floor(cy + outer)) : height - 1;
    for (let y = top; y <= bottom; y++) for (let x = left; x <= right; x++) {
      const dx = x - cx, dy = y - cy, d = dx * dx + dy * dy;
      if (local && d > outer * outer) continue;
      const distance = Math.sqrt(d);
      if (local && distance > inner) {
        const grain = Math.imul((dx | 0) ^ Math.imul(dy | 0, 0x9e3779b1), 0x45d9f3b) >>> 0;
        if (grain / 4294967296 < (distance - inner) / inner) continue;
      }
      const angle = direction * amount * (1 - distance / radius);
      const c = Math.cos(angle), s = Math.sin(angle);
      const sx = Math.round(cx + dx * c - dy * s), sy = Math.round(cy + dx * s + dy * c);
      if (sx >= 0 && sx < width && sy >= 0 && sy < height) copyPixel(pixels, output, sx, sy, x, y, width);
    }
    return output;
  });

export const lightBumpTransform = contract("light-bump", "Light Bump", "reconstructed-plugin-equivalent",
  { variables: freeze(["brightnessShift", "direction"]), limitation: "Export exposes state and timing but not the numeric plugin's exact luminance operator." },
  ({ random }) => ({ shift: 12 + Math.floor(random() * 53), direction: random() < .5 ? -1 : 1 }),
  (pixels, width, height, { shift, direction }) => mapPixels(pixels, (output, index) => {
    for (let channel = 0; channel < 3; channel += 1) output[index + channel] = clampByte(output[index + channel] + shift * direction);
  }));

export const recoveredConstructTransforms = freeze([
  mirrorTransform, flipTransform, invertTransform, saturateTransform, contrastTransform,
  scrollTransform, zoomTransform, recurseTransform, spinTransform, turnTransform,
  sharpenTransform, quicksandTransform, lightBumpTransform,
]);
