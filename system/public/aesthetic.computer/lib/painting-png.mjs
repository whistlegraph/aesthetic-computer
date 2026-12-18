// AC step PNGs have one unfiltered 8-bit RGBA image. Canvas2D goes through
// premultiplied alpha and cannot preserve every byte in a translucent mark.
// Keep ordinary PNGs (palettes, profiles, interlacing, other filters) on the
// browser's image path. This reader only recognizes the layout written here.
const magic = Uint8Array.of(137, 80, 78, 71, 13, 10, 26, 10);
const crcTable = Uint32Array.from({ length: 256 }, (_, n) => {
  for (let k = 0; k < 8; k++) n = (n >>> 1) ^ ((n & 1) ? 0xedb88320 : 0);
  return n;
});
function crc32(bytes) {
  let value = -1;
  for (let i = 0; i < bytes.length; i++) value = crcTable[(value ^ bytes[i]) & 255] ^ (value >>> 8);
  return (value ^ -1) >>> 0;
}
function chunk(type, data = new Uint8Array()) {
  const bytes = new Uint8Array(data.length + 12);
  const view = new DataView(bytes.buffer);
  view.setUint32(0, data.length);
  bytes.set(new TextEncoder().encode(type), 4);
  bytes.set(data, 8);
  view.setUint32(data.length + 8, crc32(bytes.subarray(4, -4)));
  return bytes;
}
const end = chunk("IEND");

export async function paintingPNG({ width, height, pixels }) {
  if (!Number.isSafeInteger(width) || !Number.isSafeInteger(height) || width < 1 || height < 1 ||
      !ArrayBuffer.isView(pixels) || pixels.BYTES_PER_ELEMENT !== 1 || pixels.length !== width * height * 4) {
    throw new TypeError("Invalid RGBA painting");
  }
  const header = new Uint8Array(13);
  const view = new DataView(header.buffer);
  view.setUint32(0, width);
  view.setUint32(4, height);
  header.set([8, 6], 8);
  const stride = width * 4;
  const raw = new Uint8Array((stride + 1) * height);
  for (let y = 0; y < height; y++) {
    raw.set(pixels.subarray(y * stride, (y + 1) * stride), y * (stride + 1) + 1);
  }
  const stream = new Blob([raw]).stream().pipeThrough(new CompressionStream("deflate"));
  const compressed = new Uint8Array(await new Response(stream).arrayBuffer());
  return new Blob([magic, chunk("IHDR", header), chunk("IDAT", compressed), end], { type: "image/png" });
}

// Bound both input and expanded size. Hand anything else to the host decoder.
export async function readPaintingPNG(blob) {
  if (!(blob instanceof Blob) || blob.size < 57 || blob.size > 80 * 1024 * 1024 ||
      typeof DecompressionStream !== "function") return null;
  const prefix = new Uint8Array(await blob.slice(0, 41).arrayBuffer());
  const head = new DataView(prefix.buffer);
  if (magic.some((v, i) => prefix[i] !== v) || head.getUint32(8) !== 13 ||
      head.getUint32(12) !== 0x49484452 || head.getUint32(24) !== 0x08060000 || prefix[28] ||
      head.getUint32(29) !== crc32(prefix.subarray(12, 29)) ||
      head.getUint32(33) !== blob.size - 57 || head.getUint32(37) !== 0x49444154) return null;
  const width = head.getUint32(16), height = head.getUint32(20);
  if (!width || !height || width > 16384 || height > 16384 || width * height > 16777216) return null;
  const bytes = new Uint8Array(await blob.arrayBuffer());
  if (end.some((v, i) => bytes[bytes.length - 12 + i] !== v) ||
      new DataView(bytes.buffer).getUint32(bytes.length - 16) !== crc32(bytes.subarray(37, -16))) return null;
  const row = width * 4 + 1;
  const pixels = new Uint8ClampedArray(width * height * 4);
  const reader = blob.slice(41, -16).stream().pipeThrough(new DecompressionStream("deflate")).getReader();
  let at = 0, out = 0;
  try {
    for (;;) {
      const { value, done } = await reader.read();
      if (done) break;
      if (at + value.length > height * row) return null;
      let i = 0;
      while (i < value.length) {
        if (at % row === 0) {
          if (value[i++] !== 0) return null;
          at++;
        }
        const count = Math.min(value.length - i, row - (at % row));
        pixels.set(value.subarray(i, i + count), out);
        at += count;
        i += count;
        out += count;
      }
    }
    return out === pixels.length ? { width, height, pixels } : null;
  } catch {
    return null;
  } finally {
    await reader.cancel().catch(() => {});
  }
}
