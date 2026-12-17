// node rax/bin/bake-favicon.mjs
import { writeFile } from 'node:fs/promises';
import { PNG } from 'pngjs';
import { drawIcon } from '../favicon.mjs';

for (const [name, size] of [['favicon', 96], ['apple-touch-icon', 180]]) {
  const png = new PNG({ width: size, height: size });
  const edge = n => Math.round(n * size / 16);
  drawIcon((x, y, w, h, color) => {
    const pixel = Buffer.from(color.slice(1) + 'ff', 'hex');
    for (let row = edge(y); row < edge(y + h); row++) {
      png.data.fill(pixel, (row * size + edge(x)) * 4, (row * size + edge(x + w)) * 4);
    }
  }, 0, name === 'apple-touch-icon');
  await writeFile(new URL('../meta/' + name + '.png', import.meta.url), PNG.sync.write(png));
}
