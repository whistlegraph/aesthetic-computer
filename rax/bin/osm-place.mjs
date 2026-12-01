#!/usr/bin/env node
// 🗺️ A real place for rax, from open data (2026-11-30, @jeffrey: "how real
// can we make rax look … flight simulator style"): OpenStreetMap's buildings
// and streets (© OpenStreetMap contributors, ODbL) on the land's own height
// (Mapzen/Tilezen terrain tiles on AWS Open Data), in rax's metres.
//
//   node rax/bin/osm-place.mjs --osm area.json --lat <lat> --lon <lon> [--radius 300] [--grid 8] [--dem dem.json] --out place.json
//
// `--dem`: a finer land than the tiles, a header ({ E, N, cols, rows, step, zone }:
// UTM metres of its north-west corner) beside a raw little-endian float32 grid
// of the same name ending .f32, row by row from the north (e.g. a crop of a
// USGS 3DEP 1 m tile). Where it has no value the tiles answer.
//
// `--aerial photo.jpg --aerial-bbox lonMin,latMin,lonMax,latMax [--tile 96]`: a
// picture from straight above (e.g. USDA NAIP, public domain) in plain
// longitude/latitude, cut into squares of `--tile` metres, 256 pixels a side,
// written beside the place as <name>/aerial-<row>-<col>.jpg (row 0 the south).
// Give a radius that is whole tiles, and a grid that divides a tile, so no
// cell of the land crosses two pictures.
//
// `--osm` is an Overpass answer: ways with `building` or `highway`, `out geom tags`.
// The point given is the place's middle and its height is y = 0; x is metres
// east and z metres north, as rax's compass has them (view.mjs: atan2(x, z)).
// Out: { name, origin, attribution, grid: { step, cols, rows, x0, z0, heights },
//        buildings: [{ ring: [[x, z]…], base, top, kind }], roads: [{ path: [[x, z]…], width, kind }] }
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const REPO = resolve(dirname(fileURLToPath(import.meta.url)), '..', '..');
const { PNG } = createRequire(join(REPO, 'package.json'))('pngjs');
const argv = process.argv.slice(2), flag = (k, d) => { const i = argv.indexOf(`--${k}`); return i >= 0 ? argv[i + 1] : d; };
const lat0 = Number(flag('lat')), lon0 = Number(flag('lon')), radius = Number(flag('radius', 300)), step = Number(flag('grid', 8));
const osmFile = flag('osm'), out = flag('out'), tiles = flag('tiles', join(dirname(resolve(out || '.')), 'terrain'));
if (!osmFile || !out || !Number.isFinite(lat0) || !Number.isFinite(lon0)) { console.error('osm-place.mjs --osm area.json --lat L --lon L --out place.json'); process.exit(1); }

// Metres from the middle, on a small enough patch that the earth is flat.
const M_LAT = 111_320, M_LON = 111_320 * Math.cos((lat0 * Math.PI) / 180);
const local = (lat, lon) => [(lon - lon0) * M_LON, (lat - lat0) * M_LAT];

// ── the land ─────────────────────────────────────────────────────────────
// Terrarium tiles (zoom 15 near, about 4 m a pixel here; coarser far off): height = R·256 + G + B/256 − 32768.
const tileXY = (lat, lon, z) => { const N = 2 ** z; return [((lon + 180) / 360) * N, ((1 - Math.asinh(Math.tan((lat * Math.PI) / 180)) / Math.PI) / 2) * N]; };
const kept = new Map();
async function tile(tx, ty, z) {
  const key = `${z}/${tx}/${ty}`;
  if (kept.has(key)) return kept.get(key);
  mkdirSync(tiles, { recursive: true });
  const file = join(tiles, `t${z}-${tx}-${ty}.png`);
  if (!existsSync(file)) {
    const r = await fetch(`https://s3.amazonaws.com/elevation-tiles-prod/terrarium/${z}/${tx}/${ty}.png`);
    if (!r.ok) throw new Error(`terrain tile ${key}: ${r.status}`);
    writeFileSync(file, Buffer.from(await r.arrayBuffer()));
  }
  const png = PNG.sync.read(readFileSync(file));
  kept.set(key, png);
  return png;
}
let height = async function (lat, lon, z = 15) {
  const [fx, fy] = tileXY(lat, lon, z), px = (fx % 1) * 256 - 0.5, py = (fy % 1) * 256 - 0.5;
  const at = async (ix, iy) => {
    let tx = Math.floor(fx), ty = Math.floor(fy);
    if (ix < 0) { tx--; ix += 256; } if (ix > 255) { tx++; ix -= 256; }
    if (iy < 0) { ty--; iy += 256; } if (iy > 255) { ty++; iy -= 256; }
    const { data } = await tile(tx, ty, z), o = (iy * 256 + ix) * 4;
    return data[o] * 256 + data[o + 1] + data[o + 2] / 256 - 32768;
  };
  const x = Math.floor(px), y = Math.floor(py), u = px - x, v = py - y;
  const [a, b, c, d] = await Promise.all([at(x, y), at(x + 1, y), at(x, y + 1), at(x + 1, y + 1)]);
  return (a * (1 - u) + b * u) * (1 - v) + (c * (1 - u) + d * u) * v;
}
// UTM (WGS84), for a DEM laid out in it.
function utm(lat, lon, zone) {
  const a = 6378137, f = 1 / 298.257223563, e2 = f * (2 - f), k0 = 0.9996, ep = e2 / (1 - e2);
  const φ = (lat * Math.PI) / 180, λ = (lon * Math.PI) / 180, λ0 = (((zone - 1) * 6 - 180 + 3) * Math.PI) / 180;
  const N = a / Math.sqrt(1 - e2 * Math.sin(φ) ** 2), T = Math.tan(φ) ** 2, C = ep * Math.cos(φ) ** 2, A = Math.cos(φ) * (λ - λ0);
  const M = a * ((1 - e2 / 4 - (3 * e2 ** 2) / 64 - (5 * e2 ** 3) / 256) * φ - ((3 * e2) / 8 + (3 * e2 ** 2) / 32 + (45 * e2 ** 3) / 1024) * Math.sin(2 * φ)
    + ((15 * e2 ** 2) / 256 + (45 * e2 ** 3) / 1024) * Math.sin(4 * φ) - ((35 * e2 ** 3) / 3072) * Math.sin(6 * φ));
  return [k0 * N * (A + ((1 - T + C) * A ** 3) / 6 + ((5 - 18 * T + T * T + 72 * C - 58 * ep) * A ** 5) / 120) + 500000,
    k0 * (M + N * Math.tan(φ) * ((A * A) / 2 + ((5 - T + 9 * C + 4 * C * C) * A ** 4) / 24 + ((61 - 58 * T + T * T + 600 * C - 330 * ep) * A ** 6) / 720))];
}
let demHeight = null;
if (flag('dem')) {
  const head = JSON.parse(readFileSync(flag('dem'), 'utf8')), raw = readFileSync(flag('dem').replace(/\.json$/, '.f32'));
  const grid = new Float32Array(raw.buffer, raw.byteOffset, head.cols * head.rows);
  demHeight = (lat, lon) => {
    const [e, n] = utm(lat, lon, head.zone), fc = (e - head.E) / head.step - 0.5, fr = (head.N - n) / head.step - 0.5;
    const c = Math.floor(fc), r = Math.floor(fr), u = fc - c, v = fr - r;
    if (c < 0 || r < 0 || c + 1 >= head.cols || r + 1 >= head.rows) return null;
    const h = (i, j) => grid[j * head.cols + i], vals = [h(c, r), h(c + 1, r), h(c, r + 1), h(c + 1, r + 1)];
    if (vals.some((x) => !Number.isFinite(x) || x < -1000)) return null;
    return (vals[0] * (1 - u) + vals[1] * u) * (1 - v) + (vals[2] * (1 - u) + vals[3] * u) * v;
  };
}
const tileHeight = height;
height = async (lat, lon, z = 15) => (z === 15 ? demHeight?.(lat, lon) : null) ?? tileHeight(lat, lon, z);
const ground0 = await height(lat0, lon0);
const cols = Math.floor((2 * radius) / step) + 1, rows = cols, x0 = -radius, z0 = -radius;
const heights = [];
for (let r = 0; r < rows; r++) for (let c = 0; c < cols; c++) {
  const x = x0 + c * step, z = z0 + r * step;
  heights.push(+((await height(lat0 + z / M_LAT, lon0 + x / M_LON)) - ground0).toFixed(2));
}
const groundAt = (x, z) => {
  const fc = Math.min(cols - 1.001, Math.max(0, (x - x0) / step)), fr = Math.min(rows - 1.001, Math.max(0, (z - z0) / step));
  const c = Math.floor(fc), r = Math.floor(fr), u = fc - c, v = fr - r, h = (i, j) => heights[j * cols + i];
  return (h(c, r) * (1 - u) + h(c + 1, r) * u) * (1 - v) + (h(c, r + 1) * (1 - u) + h(c + 1, r + 1) * u) * v;
};

// ── buildings and streets ───────────────────────────────────────────────
const inside = ([x, z]) => Math.abs(x) <= radius && Math.abs(z) <= radius;
const osm = JSON.parse(readFileSync(osmFile, 'utf8'));
const buildings = [], roads = [];
const ROAD_WIDTH = { motorway: 14, trunk: 12, primary: 12, secondary: 10, tertiary: 9, residential: 7, unclassified: 6, service: 4, footway: 2, path: 1.5, steps: 2, cycleway: 2, pedestrian: 4, living_street: 5 };
for (const way of osm.elements || []) {
  if (way.type !== 'way' || !Array.isArray(way.geometry)) continue;
  const pts = way.geometry.map((g) => local(g.lat, g.lon).map((n) => +n.toFixed(2)));
  const tags = way.tags || {};
  if (tags.building) {
    if (pts.length > 1 && pts[0][0] === pts.at(-1)[0] && pts[0][1] === pts.at(-1)[1]) pts.pop();
    if (pts.length < 3 || !pts.every(inside)) continue;
    const floors = Number(tags['building:levels']), tall = Number.parseFloat(tags.height);
    const rise = Number.isFinite(tall) && tall > 0 ? tall : Number.isFinite(floors) && floors > 0 ? floors * 3.2 : 4;
    // (Walls start at the lowest ground round the footprint; the roof is the height given over the footprint's average ground, as LA County measures it.)
    const under = pts.map(([x, z]) => groundAt(x, z)), base = Math.min(...under), mean = under.reduce((s, h) => s + h, 0) / under.length;
    buildings.push({ ring: pts, base: +base.toFixed(2), top: +Math.max(base + 2.4, mean + rise).toFixed(2), rise: +rise.toFixed(2), kind: tags.building });
  } else if (tags.highway && ROAD_WIDTH[tags.highway]) {
    const path = pts.filter(inside);
    if (path.length >= 2) roads.push({ path, width: ROAD_WIDTH[tags.highway], kind: tags.highway });
  }
}
// ── the skyline ─────────────────────────────────────────────────────────
// `--skyline tall.json [--far 4000] [--far-grid 100]`: another Overpass answer,
// the tall buildings round about (e.g. height ≥ 40 m within --far metres), and
// the land out to --far on a coarse grid (terrain zoom 12), so the city's
// towers stand where they stand, on their own ground, seen from the place.
let far = null;
const skyline = [];
if (flag('skyline')) {
  const reach = Number(flag('far', 4000)), coarse = Number(flag('far-grid', 100)), zf = 12;
  const fc = Math.floor((2 * reach) / coarse) + 1, fheights = [];
  for (let r = 0; r < fc; r++) for (let c = 0; c < fc; c++) {
    const x = -reach + c * coarse, z = -reach + r * coarse;
    fheights.push(+((await height(lat0 + z / M_LAT, lon0 + x / M_LON, zf)) - ground0).toFixed(1));
  }
  far = { step: coarse, cols: fc, rows: fc, x0: -reach, z0: -reach, heights: fheights, hole: radius };
  const farAt = (x, z) => landAt({ ...far }, x, z);
  const metres = (h) => Number.parseFloat(String(h)) * (/ft|'/.test(String(h)) && !/^\s*[\d.]+\s*(m|;|$)/.test(String(h)) ? 0.3048 : 1);
  for (const way of JSON.parse(readFileSync(flag('skyline'), 'utf8')).elements || []) {
    if (way.type !== 'way' || !Array.isArray(way.geometry) || !way.tags?.building) continue;
    const pts = way.geometry.map((g) => local(g.lat, g.lon).map((n) => +n.toFixed(1)));
    if (pts.length > 1 && pts[0][0] === pts.at(-1)[0] && pts[0][1] === pts.at(-1)[1]) pts.pop();
    if (pts.length < 3) continue;
    const cx = pts.reduce((s, p) => s + p[0], 0) / pts.length, cz = pts.reduce((s, p) => s + p[1], 0) / pts.length;
    if (Math.hypot(cx, cz) > reach || (Math.abs(cx) <= radius && Math.abs(cz) <= radius)) continue; // (the place has its own)
    const rise = metres(way.tags.height);
    if (!(rise > 0)) continue;
    const under = pts.map(([x, z]) => farAt(x, z)), base = Math.min(...under);
    skyline.push({ ring: pts, base: +base.toFixed(1), top: +(base + rise).toFixed(1), rise: +rise.toFixed(1), name: way.tags.name || null });
  }
}
function landAt({ step, cols, rows, x0, z0, heights }, x, z) {
  const fc = Math.min(cols - 1.001, Math.max(0, (x - x0) / step)), fr = Math.min(rows - 1.001, Math.max(0, (z - z0) / step));
  const c = Math.floor(fc), r = Math.floor(fr), u = fc - c, v = fr - r, h = (i, j) => heights[j * cols + i];
  return (h(c, r) * (1 - u) + h(c + 1, r) * u) * (1 - v) + (h(c, r + 1) * (1 - u) + h(c + 1, r + 1) * u) * v;
}

// ── the picture from above ─────────────────────────────────────────────
let aerial = null;
if (flag('aerial')) {
  const sharp = createRequire(join(REPO, 'package.json'))('sharp');
  const [lonMin, latMin, lonMax, latMax] = flag('aerial-bbox').split(',').map(Number), size = Number(flag('tile', 96));
  const tilesN = Math.round((2 * radius) / size);
  if (Math.abs(tilesN * size - 2 * radius) > 1e-6 || Math.abs(size / step - Math.round(size / step)) > 1e-6) throw new Error('--radius must be whole tiles and --grid must divide --tile');
  const photo = sharp(flag('aerial')), { width, height: tall } = await photo.metadata();
  const px = (x) => ((lon0 + x / M_LON - lonMin) / (lonMax - lonMin)) * width, py = (z) => ((latMax - (lat0 + z / M_LAT)) / (latMax - latMin)) * tall;
  const dir = join(dirname(resolve(out)), flag('name', 'place'));
  mkdirSync(dir, { recursive: true });
  for (let r = 0; r < tilesN; r++) for (let c = 0; c < tilesN; c++) {
    const xa = -radius + c * size, za = -radius + r * size;
    const left = Math.round(px(xa)), right = Math.round(px(xa + size)), top = Math.round(py(za + size)), bottom = Math.round(py(za));
    await sharp(flag('aerial')).extract({ left, top, width: right - left, height: bottom - top }).resize(256, 256).jpeg({ quality: 86 }).toFile(join(dir, `aerial-${r}-${c}.jpg`));
  }
  aerial = { tile: size, cols: tilesN, rows: tilesN, x0: -radius, z0: -radius, source: flag('aerial-source', 'USDA NAIP (public domain)') };
}
mkdirSync(dirname(resolve(out)), { recursive: true });
writeFileSync(out, JSON.stringify({
  name: flag('name', 'place'), origin: { lat: lat0, lon: lon0, ground: +ground0.toFixed(2) },
  attribution: '© OpenStreetMap contributors (ODbL); terrain: Mapzen/Tilezen on AWS Open Data',
  grid: { step, cols, rows, x0, z0, heights }, buildings, roads, aerial, far, skyline,
}));
const span = [Math.min(...heights), Math.max(...heights)];
console.log(`✓ ${out}: ${buildings.length} buildings, ${roads.length} streets, ${skyline.length} towers, land ${span[0].toFixed(1)}…${span[1].toFixed(1)} m about the middle`);
