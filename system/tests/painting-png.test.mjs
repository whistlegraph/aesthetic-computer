import test from "node:test";
import assert from "node:assert/strict";
import { PNG } from "pngjs";
import { paintingPNG, readPaintingPNG } from "../public/aesthetic.computer/lib/painting-png.mjs";

test("a painting step retains straight RGBA across both PNG readers", async () => {
  const width = 257, height = 79;
  const pixels = new Uint8ClampedArray(width * height * 4);
  // A real Bits pixel became [207, 197, 35, 192] after a Canvas2D round-trip.
  for (let i = 0; i < pixels.length; i += 4) pixels.set([207, 197, 34, (i / 4) % 256], i);
  const encoded = await paintingPNG({ width, height, pixels });
  assert.equal(encoded.type, "image/png");
  const decoded = PNG.sync.read(Buffer.from(await encoded.arrayBuffer()));
  assert.equal(decoded.width, width);
  assert.equal(decoded.height, height);
  assert.deepEqual(decoded.data, Buffer.from(pixels));
  assert.deepEqual(await readPaintingPNG(encoded), { width, height, pixels });
});

test("invalid input and other PNG layouts stay off the recording fast path", async () => {
  const width = 2, height = 2;
  await assert.rejects(paintingPNG({ width, height, pixels: new Uint8Array(8) }), /Invalid/);
  const blob = await paintingPNG({ width, height, pixels: new Uint8Array(16) });
  const corrupt = new Uint8Array(await blob.arrayBuffer());
  corrupt[42] ^= 1;
  assert.equal(await readPaintingPNG(new Blob([corrupt])), null);
  assert.equal(await readPaintingPNG(blob.slice(0, -1)), null);
  const filtered = PNG.sync.write({ width, height, data: Buffer.alloc(16) }, { filterType: 1 });
  assert.equal(await readPaintingPNG(new Blob([filtered])), null);
  assert.equal(await readPaintingPNG(new Blob(["hello"])), null);
});
