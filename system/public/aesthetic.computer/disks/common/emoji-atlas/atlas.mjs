// Color glyphs derived from Noto Color Emoji 2.057 (SIL OFL 1.1).
// Emoji ordering from Unicode 18.0 (Unicode License v3). See adjacent licenses.
import { keys, revision } from "./data.mjs";

export const atlasKeys = keys.split(" ");
const glyphsPerPage = 64;
const bytesPerGlyph = 16 * 4 + 16 * 16 / 2;
const decodedPages = new Map();

const pending = new Map(), retryAfter = new Map();
const blockSize = glyphsPerPage * bytesPerGlyph;
const localFile = `atlas-${revision}.bin`;
const totalBytes = atlasKeys.length * bytesPerGlyph;
let offline;

function installOffline(bytes) {
  if (bytes.length !== totalBytes) throw Error("Incomplete local emoji atlas");
  for (let pos = 0; pos < bytes.length; pos += blockSize)
    decodedPages.set(pos / blockSize, bytes.subarray(pos, pos + blockSize));
}

async function fetchBytes(url, length) {
  const response = await fetch(url, { signal: AbortSignal.timeout(6000) });
  if (!response.ok) throw Error(`Emoji artwork: HTTP ${response.status}`);
  const bytes = new Uint8Array(await response.arrayBuffer());
  if (bytes.length !== length) throw Error("Incomplete emoji artwork");
  return bytes;
}

function localAtlas() {
  // The disk worker is bundled under lib/. Rax serves the loose modules
  // under ac/ on either of its two addresses.
  const loose = import.meta.url?.includes("/disks/common/emoji-atlas/");
  return loose ? new URL(localFile, import.meta.url) : `/aesthetic.computer/disks/common/emoji-atlas/${localFile}`;
}

function pageFor(index) {
  const page = Math.floor(index / glyphsPerPage);
  if (decodedPages.has(page)) return;
  // Offline Node renderers evaluate and paint synchronously.
  const fs = globalThis.process?.getBuiltinModule?.("fs");
  if (fs && import.meta.url?.startsWith("file:")) {
    installOffline(fs.readFileSync(localAtlas()));
    return;
  }
  if (pending.has(page)) return pending.get(page);
  if ((retryAfter.get(page) || 0) > Date.now()) return;
  const request = fetchBytes(`https://assets.aesthetic.computer/type/emoji-18-${revision}/${page}.bin`,
    Math.min(blockSize, totalBytes - page * blockSize))
    .then(bytes => decodedPages.set(page, bytes))
    .catch(() => {
      offline ??= fetchBytes(localAtlas(), totalBytes).then(installOffline).finally(() => { offline = null; });
      return offline;
    })
    .catch(() => { retryAfter.set(page, Date.now() + 5000); })
    .finally(() => pending.delete(page));
  pending.set(page, request);
  return request;
}

export { pageFor as prepareAtlasSprite };

export function atlasSprite(index) {
  if (!Number.isInteger(index) || index < 0 || index >= atlasKeys.length) return null;
  const page = Math.floor(index / glyphsPerPage);
  pageFor(index);
  const bytes = decodedPages.get(page);
  if (!bytes) return null;
  const palette = index % glyphsPerPage * bytesPerGlyph;
  const indices = palette + 16 * 4;
  const pixels = new Uint8ClampedArray(16 * 16 * 4);
  for (let i = 0; i < 256; i++) {
    const pair = bytes[indices + (i >> 1)];
    const color = palette + ((i & 1) ? pair & 15 : pair >> 4) * 4;
    pixels.set(bytes.subarray(color, color + 4), i * 4);
  }
  return { width: 16, height: 16, pixels };
}
