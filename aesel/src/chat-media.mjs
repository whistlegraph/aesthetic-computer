// Hotlinks and pictures for the public rooms (Laer Klokken, Aesthetic Network).
//
// The web chat (system/public/aesthetic.computer/lib/chat-highlighting.mjs)
// turns @handles, URLs, 'prompts', #paintings, $kidlisp, *clocks, !tapes and
// r8dio into places to click. The terminal reads a message the same way and
// gives each one an address: the terminal underlines it as an OSC 8 hyperlink,
// and a click on it opens that address (ac-link.mjs decides app or browser).
//
// A painting code or an image address is also a picture. ChatMedia fetches it
// once, decodes it (PNG natively; anything else through sips, magick or
// ffmpeg when the machine has one), shrinks it to a few rows of half-block
// cells and keeps those rows, so a frame only pastes what was already drawn.
import { inflateSync } from "node:zlib";
import { execFile, spawn } from "node:child_process";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const SITE = "https://aesthetic.computer";
const IMAGE_FILE = /\.(png|jpe?g|gif|webp|bmp)(\?[^\s]*)?$/i;
const YOUTUBE = /(?:youtube\.com\/(?:watch\?v=|shorts\/|embed\/)|youtu\.be\/)([a-zA-Z0-9_-]{11})/;

/** A picture for a painting code, as the site serves it. */
export const paintingImage = (code) => `${SITE}/media/paintings/${code}.png`;

const inside = (ranges, at) => ranges.some((range) => at >= range.start && at < range.end);
const url = (text) => text.replace(/[.,;!?)\]}'"]+$/g, "");

/**
 * The hotlinks in one message, in order and never overlapping:
 * { start, end, type, text, url, media? } with `media` the picture to show.
 */
export function hotlinks(text) {
  const found = [];
  const urls = [];
  let match;
  const take = (start, end, element) => {
    if (found.some((other) => start < other.end && end > other.start)) return;
    found.push({ start, end, text: text.slice(start, end), ...element });
  };
  // Web addresses first; a #tag or @name inside one is part of the address.
  const addresses = /(https?:\/\/[^\s<>"'`]+|www\.[^\s<>"'`]+)/g;
  while ((match = addresses.exec(text)) !== null) {
    const clean = url(match[0]);
    if (!clean) continue;
    const href = /^www\./i.test(clean) ? `https://${clean}` : clean;
    urls.push({ start: match.index, end: match.index + clean.length });
    const tube = YOUTUBE.exec(href);
    take(match.index, match.index + clean.length, tube
      ? { type: "youtube", url: href, videoId: tube[1] }
      : { type: "url", url: href, media: IMAGE_FILE.test(href) ? href : undefined });
  }
  const emails = /[a-z0-9._%+-]+@[a-z0-9.-]+\.[a-z]{2,}/gi;
  const mails = [];
  while ((match = emails.exec(text)) !== null) {
    mails.push({ start: match.index, end: match.index + match[0].length });
    take(match.index, match.index + match[0].length, { type: "email", url: `mailto:${match[0]}` });
  }
  const handles = /@[a-z0-9]+(?:[._][a-z0-9]+)*/gi;
  while ((match = handles.exec(text)) !== null) {
    if (inside(urls, match.index) || inside(mails, match.index)) continue;
    take(match.index, match.index + match[0].length, { type: "handle", url: `${SITE}/${match[0]}` });
  }
  // A 'prompt' between single quotes, after a space or a bracket, so that
  // contractions stay words. '>x' is a prompt command, '#x' a painting.
  const prompts = /(?:^|[\s([{])'([^'\n]+)'/g;
  while ((match = prompts.exec(text)) !== null) {
    const start = match.index + match[0].indexOf("'");
    const inner = match[1].trim();
    if (!inner || inside(urls, start)) continue;
    const target = inner.startsWith(">") ? `prompt~${inner.slice(1).trim()}` : inner.startsWith("#") ? `painting#${inner.slice(1)}` : inner;
    take(start, start + match[1].length + 2, { type: "prompt", url: `${SITE}/${encodeURI(target)}`, media: inner.startsWith("#") ? paintingImage(inner.slice(1)) : undefined });
  }
  const codes = /(?:^|[\s([{])([#$*!])([a-z0-9]+)\b/gi;
  while ((match = codes.exec(text)) !== null) {
    const start = match.index + match[0].indexOf(match[1]);
    if (inside(urls, start)) continue;
    const [, mark, code] = match;
    const type = { "#": "painting", $: "kidlisp", "*": "clock", "!": "tape" }[mark];
    const path = mark === "#" ? `painting#${code}` : `${mark}${code}`;
    take(start, start + 1 + code.length, { type, url: `${SITE}/${path}`, media: mark === "#" ? paintingImage(code) : undefined });
  }
  const radio = /(?<![@\w])r8dio\b/gi;
  while ((match = radio.exec(text)) !== null) {
    take(match.index, match.index + match[0].length, { type: "r8dio", url: `${SITE}/r8dio` });
  }
  return found.sort((a, b) => a.start - b.start);
}

// ---------------------------------------------------------------------------
// Pictures.

/** Decode a PNG into { width, height, rgba }. Interlaced files are refused. */
export function decodePNG(bytes) {
  const data = Buffer.from(bytes);
  if (data.length < 8 || data.readUInt32BE(0) !== 0x89504e47 || data.readUInt32BE(4) !== 0x0d0a1a0a) throw new Error("not a PNG");
  let at = 8, width = 0, height = 0, depth = 8, type = 0, palette = null, alpha = null;
  const idat = [];
  while (at + 8 <= data.length) {
    const length = data.readUInt32BE(at), name = data.toString("latin1", at + 4, at + 8);
    const body = data.subarray(at + 8, at + 8 + length);
    if (name === "IHDR") {
      width = body.readUInt32BE(0); height = body.readUInt32BE(4); depth = body[8]; type = body[9];
      if (body[12]) throw new Error("interlaced PNG");
    } else if (name === "PLTE") palette = body;
    else if (name === "tRNS") alpha = body;
    else if (name === "IDAT") idat.push(body);
    else if (name === "IEND") break;
    at += 12 + length;
  }
  if (!width || !height || width * height > 16_000_000) throw new Error("bad PNG size");
  const channels = { 0: 1, 2: 3, 3: 1, 4: 2, 6: 4 }[type];
  if (!channels || ![1, 2, 4, 8, 16].includes(depth)) throw new Error("unsupported PNG");
  const raw = inflateSync(Buffer.concat(idat));
  const bpp = Math.max(1, Math.ceil((channels * depth) / 8));
  const stride = Math.ceil((width * channels * depth) / 8);
  const scan = Buffer.alloc(stride), prior = Buffer.alloc(stride);
  const rgba = new Uint8Array(width * height * 4);
  const max = (1 << depth) - 1;
  let src = 0;
  for (let y = 0; y < height; y++) {
    const filter = raw[src++];
    raw.copy(scan, 0, src, src + stride); src += stride;
    for (let i = 0; i < stride; i++) {
      const a = i >= bpp ? scan[i - bpp] : 0, b = prior[i], c = i >= bpp ? prior[i - bpp] : 0;
      let value = scan[i];
      if (filter === 1) value += a;
      else if (filter === 2) value += b;
      else if (filter === 3) value += (a + b) >> 1;
      else if (filter === 4) { const p = a + b - c, pa = Math.abs(p - a), pb = Math.abs(p - b), pc = Math.abs(p - c); value += pa <= pb && pa <= pc ? a : pb <= pc ? b : c; }
      scan[i] = value & 255;
    }
    // One sample, whatever the depth, as 0–255.
    const sample = (index) => {
      if (depth === 8) return scan[index];
      if (depth === 16) return scan[index * 2];
      const bit = index * depth, value = (scan[bit >> 3] >> (8 - depth - (bit & 7))) & max;
      return type === 3 ? value : Math.round((value * 255) / max);
    };
    for (let x = 0; x < width; x++) {
      const out = (y * width + x) * 4;
      if (type === 3) {
        const index = sample(x);
        rgba[out] = palette?.[index * 3] ?? 0; rgba[out + 1] = palette?.[index * 3 + 1] ?? 0; rgba[out + 2] = palette?.[index * 3 + 2] ?? 0;
        rgba[out + 3] = alpha && index < alpha.length ? alpha[index] : 255;
      } else if (type === 0 || type === 4) {
        const grey = sample(x * channels);
        rgba[out] = rgba[out + 1] = rgba[out + 2] = grey;
        rgba[out + 3] = type === 4 ? sample(x * channels + 1) : 255;
      } else {
        rgba[out] = sample(x * channels); rgba[out + 1] = sample(x * channels + 1); rgba[out + 2] = sample(x * channels + 2);
        rgba[out + 3] = type === 6 ? sample(x * channels + 3) : 255;
      }
    }
    scan.copy(prior);
  }
  return { width, height, rgba };
}

/** Decode a binary PPM (P6), as the converters write it. */
export function decodePPM(bytes) {
  const data = Buffer.from(bytes);
  const header = /^P6\s+(\d+)\s+(\d+)\s+(\d+)\s/.exec(data.toString("latin1", 0, 64));
  if (!header) throw new Error("not a PPM");
  const width = Number(header[1]), height = Number(header[2]);
  const pixels = data.subarray(header[0].length);
  const rgba = new Uint8Array(width * height * 4);
  for (let i = 0; i < width * height; i++) { rgba[i * 4] = pixels[i * 3]; rgba[i * 4 + 1] = pixels[i * 3 + 1]; rgba[i * 4 + 2] = pixels[i * 3 + 2]; rgba[i * 4 + 3] = 255; }
  return { width, height, rgba };
}

/** Shrink to fit `cells` columns by `rows` rows of half blocks, laid on `ground`. */
export function fitPixels(image, cells, rows, ground = [40, 28, 56]) {
  const boxW = Math.max(1, cells), boxH = Math.max(2, rows * 2);
  const scale = Math.min(1, boxW / image.width, boxH / image.height);
  const width = Math.max(1, Math.round(image.width * scale)), height = Math.max(1, Math.round(image.height * scale));
  const rgb = new Uint8Array(width * height * 3);
  for (let y = 0; y < height; y++) {
    const y0 = Math.floor((y * image.height) / height), y1 = Math.max(y0 + 1, Math.floor(((y + 1) * image.height) / height));
    for (let x = 0; x < width; x++) {
      const x0 = Math.floor((x * image.width) / width), x1 = Math.max(x0 + 1, Math.floor(((x + 1) * image.width) / width));
      let r = 0, g = 0, b = 0, n = 0;
      for (let sy = y0; sy < y1; sy++) for (let sx = x0; sx < x1; sx++) {
        const at = (sy * image.width + sx) * 4, a = image.rgba[at + 3] / 255;
        r += image.rgba[at] * a + ground[0] * (1 - a); g += image.rgba[at + 1] * a + ground[1] * (1 - a); b += image.rgba[at + 2] * a + ground[2] * (1 - a); n++;
      }
      const out = (y * width + x) * 3;
      rgb[out] = Math.round(r / n); rgb[out + 1] = Math.round(g / n); rgb[out + 2] = Math.round(b / n);
    }
  }
  return { width, height, rgb };
}

/** Half-block rows (truecolor) for a fitted picture; the renderer prefixes and pads them. */
export function halfBlockRows(fitted, ground = [40, 28, 56]) {
  const rows = [];
  const at = (x, y) => y < fitted.height ? [fitted.rgb[(y * fitted.width + x) * 3], fitted.rgb[(y * fitted.width + x) * 3 + 1], fitted.rgb[(y * fitted.width + x) * 3 + 2]] : ground;
  for (let y = 0; y < fitted.height; y += 2) {
    let row = "";
    for (let x = 0; x < fitted.width; x++) {
      const [r, g, b] = at(x, y), [r2, g2, b2] = at(x, y + 1);
      row += `\x1b[38;2;${r};${g};${b}m\x1b[48;2;${r2};${g2};${b2}m▀`;
    }
    rows.push(row + "\x1b[0m");
  }
  return rows;
}

/** Decode a Windows bitmap (24- or 32-bit, as sips writes), transparency laid on `ground`. */
export function decodeBMP(bytes, ground = [40, 28, 56]) {
  const data = Buffer.from(bytes);
  if (data.toString("latin1", 0, 2) !== "BM") throw new Error("not a BMP");
  const offset = data.readUInt32LE(10), width = data.readInt32LE(18), tall = data.readInt32LE(22), depth = data.readUInt16LE(28) / 8;
  if (depth < 3) throw new Error("unsupported BMP");
  const height = Math.abs(tall), stride = Math.ceil((width * depth) / 4) * 4;
  const rgba = new Uint8Array(width * height * 4);
  for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
    const at = offset + (tall > 0 ? height - 1 - y : y) * stride + x * depth, out = (y * width + x) * 4;
    const alpha = depth === 4 ? data[at + 3] / 255 : 1;
    rgba[out] = Math.round(data[at + 2] * alpha + ground[0] * (1 - alpha));
    rgba[out + 1] = Math.round(data[at + 1] * alpha + ground[1] * (1 - alpha));
    rgba[out + 2] = Math.round(data[at] * alpha + ground[2] * (1 - alpha));
    rgba[out + 3] = 255;
  }
  return { width, height, rgba };
}

const found = new Map();
const which = (name) => {
  if (!found.has(name)) found.set(name, new Promise((resolve) => execFile(process.platform === "win32" ? "where" : "which", [name], (error, stdout) => resolve(error ? "" : String(stdout).trim().split("\n")[0]))));
  return found.get(name);
};

/**
 * Any picture, shrunk to fit cells × rows*2 pixels by a converter on this
 * machine (sips on a Mac, else ImageMagick, else ffmpeg), as { width, height,
 * rgba }; null when none can read it.
 */
export async function convertPicture(bytes, cells, rows, platform = process.platform) {
  const w = Math.max(1, cells), h = Math.max(2, rows * 2);
  const run = (command, args, input) => new Promise((resolve) => {
    const child = spawn(command, args, { stdio: ["pipe", "pipe", "ignore"] });
    const out = [];
    const timer = setTimeout(() => child.kill("SIGKILL"), 15000);
    child.stdout.on("data", (chunk) => out.push(chunk));
    child.on("error", () => { clearTimeout(timer); resolve(null); });
    child.on("close", (code) => { clearTimeout(timer); resolve(code === 0 ? Buffer.concat(out) : null); });
    child.stdin.on("error", () => {});
    child.stdin.end(input);
  });
  const attempt = (decode) => (output) => { if (!output) return null; try { return decode(output); } catch { return null; } };
  if (platform === "darwin" && await which("sips")) {
    const scratch = mkdtempSync(join(tmpdir(), "aesel-chat-"));
    try {
      const file = join(scratch, "picture"), bmp = join(scratch, "picture.bmp");
      writeFileSync(file, bytes);
      // -Z fits the longer side; the shorter follows, so the box is honoured on both axes.
      const side = String(Math.max(w, h));
      const ok = await run("sips", ["-s", "format", "bmp", "-Z", side, file, "--out", bmp]);
      if (ok !== null) {
        const image = attempt(decodeBMP)(await import("node:fs").then((fs) => fs.readFileSync(bmp)));
        if (image && (image.width > w || image.height > h)) {
          // sips sized the longer side; a wide picture may still be taller than the box.
          const fitted = fitPixels(image, w, rows);
          const rgba = new Uint8Array(fitted.width * fitted.height * 4);
          for (let i = 0; i < fitted.width * fitted.height; i++) { rgba[i * 4] = fitted.rgb[i * 3]; rgba[i * 4 + 1] = fitted.rgb[i * 3 + 1]; rgba[i * 4 + 2] = fitted.rgb[i * 3 + 2]; rgba[i * 4 + 3] = 255; }
          return { width: fitted.width, height: fitted.height, rgba };
        }
        if (image) return image;
      }
    } finally { rmSync(scratch, { recursive: true, force: true }); }
  }
  for (const tool of ["magick", "convert"]) {
    if (await which(tool)) return attempt(decodePPM)(await run(tool, ["-[0]", "-resize", `${w}x${h}`, "-background", "#281c38", "-alpha", "remove", "ppm:-"], bytes));
  }
  if (await which("ffmpeg")) {
    return attempt(decodePPM)(await run("ffmpeg", ["-loglevel", "error", "-i", "pipe:0", "-frames:v", "1", "-vf", `scale=w=${w}:h=${h}:force_original_aspect_ratio=decrease`, "-f", "image2pipe", "-vcodec", "ppm", "pipe:1"], bytes));
  }
  return null;
}

const LIMIT = 4 * 1024 * 1024;

/**
 * Pictures for the rooms: fetched once per address, decoded once, and drawn
 * once per width. rows(url, cells, rows) answers at once with what it has
 * (null while loading or when the picture cannot be shown) and starts the
 * fetch on first sight; `onchange` runs when something new can be drawn.
 */
export class ChatMedia {
  constructor({ fetch: fetchImpl = (...args) => globalThis.fetch(...args), onchange = () => {}, convert = convertPicture, ground } = {}) {
    this.fetch = fetchImpl;
    this.onchange = onchange;
    this.convert = convert;
    this.ground = ground;
    // url → { status: "loading" | "ready" | "failed", image?, bytes?, drawn: Map<size, rows | null> }
    // `image` is a natively decoded PNG, drawn at any size here; `bytes` is a
    // picture only a converter reads, sized once per size it is asked for.
    this.pictures = new Map();
  }

  /** Rows for a picture at this size, or null while it loads or when it cannot be shown. */
  rows(address, cells, rows) {
    if (!/^https:\/\//.test(address) || cells < 4 || rows < 1) return null;
    const size = `${cells}×${rows}`;
    let entry = this.pictures.get(address);
    if (!entry) {
      entry = { status: "loading", drawn: new Map() };
      this.pictures.set(address, entry);
      this.load(address, entry, cells, rows);
    }
    if (entry.status !== "ready") return null;
    if (!entry.drawn.has(size)) {
      if (entry.image) entry.drawn.set(size, halfBlockRows(fitPixels(entry.image, cells, rows, this.ground), this.ground));
      else { entry.drawn.set(size, null); this.resize(address, entry, cells, rows); }
    }
    return entry.drawn.get(size);
  }

  async load(address, entry, cells, rows) {
    try {
      const response = await this.fetch(address, { signal: AbortSignal.timeout(12000), headers: { Accept: "image/*" } });
      if (!response.ok) throw new Error(`HTTP ${response.status}`);
      const type = response.headers?.get?.("content-type") || "";
      if (type && !/^image\//.test(type)) throw new Error(type);
      if ((Number(response.headers?.get?.("content-length")) || 0) > LIMIT) throw new Error("too large");
      const bytes = Buffer.from(await response.arrayBuffer());
      if (bytes.length > LIMIT) throw new Error("too large");
      try { entry.image = decodePNG(bytes); }
      catch {
        const image = await this.convert(bytes, cells, rows);
        if (!image) throw new Error("no decoder");
        entry.bytes = bytes;
        entry.drawn.set(`${cells}×${rows}`, halfBlockRows(fitPixels(image, cells, rows, this.ground), this.ground));
      }
      entry.status = "ready";
    } catch {
      entry.status = "failed";
    }
    this.onchange();
  }

  async resize(address, entry, cells, rows) {
    if (!entry.bytes) return;
    const image = await this.convert(entry.bytes, cells, rows);
    if (!image || this.pictures.get(address) !== entry) return;
    entry.drawn.set(`${cells}×${rows}`, halfBlockRows(fitPixels(image, cells, rows, this.ground), this.ground));
    this.onchange();
  }

  forget() { this.pictures.clear(); }
}
