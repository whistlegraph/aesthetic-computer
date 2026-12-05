// Room broadcasts use a fixed 64×36 RGB565 face. Flat menu colours compress into
// runs; camera frames may use raw pixels, keeping either packet below 8 KiB.
export const FACE_COLS = 64,
  FACE_ROWS = 36;
export function scaleFace({ cols, rows, pixels }, width = FACE_COLS, height = FACE_ROWS) {
  const out = new Uint8ClampedArray(width * height * 4);
  for (let y = 0; y < height; y++)
    for (let x = 0; x < width; x++) {
      const src =
          (Math.min(rows - 1, Math.floor(((y + 0.5) * rows) / height)) * cols +
            Math.min(cols - 1, Math.floor(((x + 0.5) * cols) / width))) *
          4,
        dst = (y * width + x) * 4;
      out[dst] = pixels[src];
      out[dst + 1] = pixels[src + 1];
      out[dst + 2] = pixels[src + 2];
      out[dst + 3] = 255;
    }
  return { cols: width, rows: height, pixels: out };
}
export function encodeFace({ pixels }) {
  const raw = [],
    runs = [];
  let last = -1,
    count = 0;
  for (let i = 0; i < FACE_COLS * FACE_ROWS * 4; i += 4) {
    const c = ((pixels[i] >> 3) << 11) | ((pixels[i + 1] >> 2) << 5) | (pixels[i + 2] >> 3);
    raw.push(c & 255, c >> 8);
    if (c === last && count < 255) count++;
    else {
      if (count) runs.push(count, last & 255, last >> 8);
      last = c;
      count = 1;
    }
  }
  runs.push(count, last & 255, last >> 8);
  const compressed = runs.length < raw.length;
  return (compressed ? 'r' : 'p') + btoa(String.fromCharCode(...(compressed ? runs : raw)));
}
export function readFace(image, paint = true) {
  if (typeof image !== 'string' || image.length > 6145 || !/^[rp][A-Za-z0-9+/]+={0,2}$/.test(image))
    return null;
  let bytes;
  try {
    bytes = atob(image.slice(1));
  } catch {
    return null;
  }
  const run = image[0] === 'r',
    stride = run ? 3 : 2,
    size = FACE_COLS * FACE_ROWS;
  if (!bytes.length || bytes.length % stride || (!run && bytes.length !== size * 2)) return null;
  const pixels = paint ? new Uint8ClampedArray(size * 4) : null;
  let pos = 0;
  for (let i = 0; i < bytes.length; i += stride) {
    const count = run ? bytes.charCodeAt(i) : 1,
      j = run ? i + 1 : i;
    if (!count || pos + count > size) return null;
    if (paint) {
      const c = bytes.charCodeAt(j) | (bytes.charCodeAt(j + 1) << 8),
        r = c >> 11,
        g = (c >> 5) & 63,
        b = c & 31;
      for (let n = pos; n < pos + count; n++) {
        const k = n * 4;
        pixels[k] = (r << 3) | (r >> 2);
        pixels[k + 1] = (g << 2) | (g >> 4);
        pixels[k + 2] = (b << 3) | (b >> 2);
        pixels[k + 3] = 255;
      }
    }
    pos += count;
  }
  if (pos !== size) return null;
  return paint ? { cols: FACE_COLS, rows: FACE_ROWS, pixels } : true;
}
