// Both the AC stamp tool and the No Paint picker use these sources. The only
// network-capable form names one AC painting explicitly. No arbitrary URLs,
// account searches, mutable WIPs or downloadable code are accepted.
import { resolveNPAsset, npFrameIndex, npPaths, revision, npSheets } from "./np-library.mjs";
import { spritePaste } from "./nopaint-construct-sprites.mjs";
import { recordingFrames } from "./painting-playback.mjs";

const paintingAddress = /^(?:np:)?ac:painting:([A-Za-z0-9]{3,12})(:loop(?::([1-9]\d*))?)?$/;
const maxPixels = 16 * 1024 * 1024;
const retainedPixels = Symbol("AC source pixels");
const sheetInfo = new Map(npSheets.map(sheet => [sheet.path, sheet]));

function imageOf(result) {
  const image = result?.img || result;
  if (!Number.isSafeInteger(image?.width) || !Number.isSafeInteger(image.height) ||
    image.width < 1 || image.height < 1 || image.width * image.height > maxPixels ||
    image.pixels?.length !== image.width * image.height * 4) throw Error("Image unavailable");
  return image;
}

export function isNPSource(address) {
  return !!resolveNPAsset(address) || paintingAddress.test(address);
}

async function paintingGroup(code, loop, { get }, request, cache) {
  const response = await request("/api/painting-code?scope=public&code=" + code, { cache: "no-store" });
  if (!response.ok) throw Error("Painting unavailable");
  const data = await response.json();
  if (data?.code !== code || data.status !== "done" || data.public !== true || data.nuked ||
    typeof data.handle !== "string" || !data.handle) {
    throw Error("Painting unavailable");
  }
  const address = "np:ac:painting:" + code + (loop ? ":loop" : "");
  const artist = data.handle === "anon" ? null : "@" + data.handle.replace(/^@+/, "");
  // Request a recording only for an explicit loop. Share the # viewer's
  // undo/redo mapping, so a step number identifies the same visible picture.
  const result = await get.painting(code, loop ? { record: true } : undefined).by(data.handle);
  const steps = loop ? recordingFrames(result) : [{ painting: result }];
  if (steps.length < (loop ? 2 : 1)) throw Error("No painting recording");
  const assets = new Map(), seen = new Set();
  const frames = steps.map(({ painting }, i) => {
    const image = imageOf(painting);
    if (!seen.has(image)) {
      const pixels = (cache.get(retainedPixels) || 0) + image.width * image.height;
      if (pixels > maxPixels) throw Error("Painting selection too large");
      cache.set(retainedPixels, pixels);
      seen.add(image);
    }
    const sheet = loop ? address + ":" + (i + 1) : address;
    assets.set(sheet, image);
    return { sheet, x: 0, y: 0, w: image.width, h: image.height, ox: .5, oy: .5 };
  });
  // A typical drawing fits in four seconds of No Paint's five-second turn.
  const fps = loop ? Math.max(6, Math.min(60, frames.length / 4)) : 0;
  const group = { kind: "painting", frames, address, artist, loop, fps };
  return { group, assets };
}

export async function loadNPSource(address, api, { request = globalThis.fetch, cache = new Map() } = {}) {
  const match = paintingAddress.exec(address);
  if (match) {
    const [, code, animation, step] = match;
    const key = "painting:" + code + (animation ? ":loop" : "");
    if (!cache.has(key)) cache.set(key, paintingGroup(code, !!animation, api, request, cache));
    const { group, assets } = await cache.get(key);
    if (step && +step > group.frames.length) throw Error("No such painting step");
    const index = step ? +step - 1 : animation ? null : 0;
    return { group, assets, index, address: step ? group.frames[index].sheet : group.address };
  }
  const selection = resolveNPAsset(address);
  if (!selection) throw Error("Unknown No Paint address");
  const assets = new Map();
  await Promise.all(npPaths(selection).map(async path => {
    if (!cache.has(path)) cache.set(path, api.net.preload(path));
    const image = imageOf(await cache.get(path));
    const sheet = sheetInfo.get(path);
    if (image.width !== sheet.width || image.height !== sheet.height) throw Error("Wrong sprite sheet");
    assets.set(path, image);
  }));
  return { ...selection, assets };
}

export function npMark(source, tick, { x, y, scale = 1, index = source.index, angle = 0, mirrored = false }) {
  const { group, address } = source;
  const at = npFrameIndex({ group, index }, tick);
  const painting = group.kind === "painting";
  return Object.freeze({
    address, artist: group.artist,
    frame: painting ? group.frames[at].sheet : group.address + ":" + (at + 1),
    ...(painting ? {} : { revision }),
    x, y, scale, angle, mirrored,
  });
}

export function paintNPMark(api, source, mark) {
  const sprite = source.group.kind === "painting"
    ? source.group.frames.find(f => f.sheet === mark.frame)
    : source.group.frames[resolveNPAsset(mark.frame)?.index];
  if (!sprite || !spritePaste({ paste: api.paste, nopaintAssets: source.assets },
    sprite, mark.x, mark.y, mark.scale, mark)) throw Error("Missing No Paint sprite");
}

// Selection consumes the session RNG once. Render can be called repeatedly at
// the same tick. Only the Paint decision saves the actual frame and its pixels.
export function sourceProposal(source) {
  const { group, index, address } = source;
  return Object.freeze({
    version: 1, compatible: true, slug: address, label: address,
    generate({ base, width, height, random }) {
      const still = index ?? (group.fps ? null : Math.floor(random() * group.frames.length));
      const sprite = group.frames[still ?? 0];
      const fit = Math.min(width / sprite.w, height / sprite.h);
      const scale = fit < 1.5 ? fit / 2 : 1 + Math.floor(random() * Math.min(3, Math.floor(fit * .75)));
      const x = Math.floor(Math.min(width - 1, width * (.22 + random() * .56)));
      const y = Math.floor(Math.min(height - 1, height * (.22 + random() * .56)));
      const parameters = Object.freeze({
        address, artist: group.artist, index: still, x, y, scale,
        ...(group.kind === "painting" ? {} : { revision }),
      });
      return Object.freeze({ ...base, kind: address,
        brush: Object.freeze({ slug: "np", params: Object.freeze([]),
          colon: Object.freeze(address.split(":").slice(1)), parameters }) });
    },
    mark(score, frame) {
      return npMark(source, frame, score.brush.parameters);
    },
    render(api, score, frame) {
      paintNPMark(api, source, npMark(source, frame, score.brush.parameters));
    },
  });
}
