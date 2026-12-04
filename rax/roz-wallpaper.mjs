// @jeffrey's $roz, published 2025-08-25. Pinned to the program in
// https://aesthetic.computer/api/store-kidlisp?code=roz and kidlisp-wasm/roz.lisp.
// Keeping the source here lets the two instrument faces work without an AC store request.
export const ROZ_SOURCE = `fade:red-blue-black-blue-red
ink (? rainbow white 0) (1s... 24 64)
line w/2 0 w/2 h
(spin (2s... -1.125 1.125)) (zoom 1.1)
(0.5s (contrast 1.05))
(scroll (? -0.1 0 0.1) (? -0.1 0 0.1))
ink (? cyan yellow magenta) 8
circle w/2 h/2 (? 2 4 8)`;

const WIDTH = 32, HEIGHT = 24, FRAME_MS = 1000 / 6;
export const rozFrame = now => Math.floor(now / FRAME_MS);
const BASE = [16, 20, 30, 255];

async function loadRoz() {
  if (typeof document === 'undefined') return null;
  const { kidlispWall } = await import('./kidlisp-wall.mjs');
  return kidlispWall('roz', { source: ROZ_SOURCE, width: WIDTH, height: HEIGHT, logical: 64 });
}

export function createRozWallpaper(load = loadRoz) {
  const tile = new Uint8ClampedArray(WIDTH * HEIGHT * 4);
  for (let i = 0; i < tile.length; i += 4) tile.set(BASE, i);
  const sizes = new Map();
  let starting = false, program = null, next = -Infinity, generation = 0;

  return function paint(screen, now = performance.now()) {
    const { width, height, pixels } = screen;
    if (!pixels || width < 1 || height < 1 || pixels.length !== width * height * 4) return;
    if (!starting) {
      starting = true;
      Promise.resolve().then(load).then(p => { program = p; }).catch(() => {});
    }
    if (program && now >= next) {
      next = now + FRAME_MS;
      try {
        const src = program.step();
        // Leave enough luminance range above the pattern for text and stations.
        for (let i = 0; i < tile.length; i += 4) {
          const luma = (src[i] + 2 * src[i + 1] + src[i + 2]) / 4;
          for (let c = 0; c < 3; c++) tile[i + c] = BASE[c] + .08 * src[i + c] + .045 * luma;
        }
        generation++;
      } catch { program = null; } // Keep the last complete frame.
    }
    const key = width + 'x' + height;
    let entry = sizes.get(key);
    if (!entry) {
      if (sizes.size >= 4) sizes.delete(sizes.keys().next().value);
      entry = { pixels: new Uint8ClampedArray(pixels.length), generation: -1 };
      sizes.set(key, entry);
    }
    if (entry.generation !== generation) {
      const out = entry.pixels;
      for (let y = 0; y < height; y++) {
        const row = Math.floor(y * HEIGHT / height) * WIDTH;
        for (let x = 0; x < width; x++) {
          const from = 4 * (row + Math.floor(x * WIDTH / width)), to = 4 * (y * width + x);
          out[to] = tile[from]; out[to + 1] = tile[from + 1]; out[to + 2] = tile[from + 2]; out[to + 3] = 255;
        }
      }
      entry.generation = generation;
    }
    pixels.set(entry.pixels);
  };
}

// Both screens in one client paint from this shared running program.
export const paintRozWallpaper = createRozWallpaper();
