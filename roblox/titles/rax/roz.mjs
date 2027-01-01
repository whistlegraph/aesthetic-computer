// $roz's tables for the trampoline's cloth, out of rax's own pinned kernel (rax/roz-kernel.mjs:
// 128 by 128, the gather maps its rasterizer makes for zoom 1.1 and for a spin of -2, -1, 1, 2
// after it, the circle's coverage, and the first picture). Written as Luau modules of base64,
// a table each, which client/Roz.luau reads.  node roblox/titles/rax/roz.mjs
import { readFileSync, writeFileSync } from 'node:fs';
import { gunzipSync } from 'node:zlib';
const kernel = readFileSync(new URL('../../../rax/roz-kernel.mjs', import.meta.url), 'utf8');
const packed = kernel.match(/atob\("([A-Za-z0-9+/=]+)"\)/)[1];
const raw = gunzipSync(Buffer.from(packed, 'base64'));
const data = new Uint32Array(raw.buffer, raw.byteOffset, raw.length / 4).slice();
const count = 128 * 128;
if (data.length !== 13 * count + 256 + 65536) throw new Error('not $roz:128');
for (let i = 1; i < data.length; i++) data[i] += data[i - 1];
let at = 0;
const take = (n = count) => data.subarray(at, at += n);
const initial = take(), zoom = take();
for (let i = 0; i < 4; i++) take(); // (the spins alone: the kernel uses them composed with the zoom)
const combined = [-2, -1, 1, 2].map(() => take());
const masks = [2, 4, 8].map(() => take());
const u16 = table => { const b = Buffer.alloc(count * 2); table.forEach((v, i) => b.writeUInt16LE(v, i * 2)); return b.toString('base64'); };
const u32 = table => Buffer.from(table.buffer, table.byteOffset, table.length * 4).toString('base64');
const spots = masks.map(m => [...m].flatMap((n, i) => (n ? [i, n] : [])));
const dir = new URL('./src/shared/', import.meta.url);
[['Zoom', zoom], ['SpinM2', combined[0]], ['SpinM1', combined[1]], ['SpinP1', combined[2]], ['SpinP2', combined[3]]].forEach(([name, table]) =>
  writeFileSync(new URL(`Roz${name}.luau`, dir), `-- Made by roz.mjs from rax/roz-kernel.mjs. Do not edit.\nreturn "${u16(table)}"\n`));
writeFileSync(new URL('RozFirst.luau', dir), `-- Made by roz.mjs from rax/roz-kernel.mjs. Do not edit. The first picture: a pixel is r | g << 8 | b << 16 | a << 24.\nreturn "${u32(initial)}"\n`);
writeFileSync(new URL('RozCircles.luau', dir), `-- Made by roz.mjs from rax/roz-kernel.mjs. Do not edit. For a radius of 2, 4 and 8: { pixel, times covered, … }.\nreturn { ${spots.map(s => `{ ${s.join(', ')} }`).join(', ')} }\n`);
console.log([0, 1, 127, 128, 8192, 16383].map(i => initial[i].toString(16)), 'circle cells', spots.map(s => s.length / 2), 'most', Math.max(...masks.map(m => Math.max(...m))));
