// The address names a source. A recorded mark also pins the exact frame and
// pixels used. Historical credits are independent of current AC identities.
import { STAMP_USERS, stampAnimationsFor } from "./nopaint-stamp-sprites.mjs";
import { objects, revision, sheets, stampHolds } from "./np-sprites.mjs";
export { revision, STAMP_USERS };

const groups = [];
const addresses = new Map();

function add(address, kind, name, label, frames, {
  loop = false, fps = 0, pingPong = false, holds = null, artist = null,
} = {}) {
  const group = Object.freeze({
    address, kind, name, label, artist, frames: Object.freeze(frames),
    loop, fps, pingPong, holds: holds && Object.freeze(holds),
  });
  groups.push(group);
  addresses.set(address.toLowerCase(), group);
}

for (const user of STAMP_USERS) {
  const artist = "@" + user;
  const { still, loops } = stampAnimationsFor(user);
  add(`np:${artist}:stamp`, "stamp", "Stamp", artist, still.frames, { artist });
  loops.forEach(({ frames, loop, fps }, i) => {
    const label = `${artist}-a-${i + 1}`;
    add(`np:${artist}:loop:${i + 1}`, "loop", "Stamp", label, frames,
      { artist, loop, fps, holds: stampHolds[label] });
  });
}
for (const [name, kind, animations] of objects) {
  animations.forEach(([label, fps, loop, cells, pingPong], i) => {
    const frames = cells.map(([sheet, x, y, w, h, ox = .5, oy = .5]) =>
      Object.freeze({ sheet: sheets[sheet].path, x, y, w, h, ox, oy }));
    add(`np:${kind}:${name.toLowerCase()}:${i + 1}`, kind, name, label, frames, { loop, fps, pingPong });
  });
}

export const npGroups = Object.freeze(groups);
export const npSheets = Object.freeze(sheets.map(sheet => Object.freeze({ ...sheet })));

// An address without a final number names a collection or animation.
// Only this parser translates between public 1-based numbers and array indices.
export function resolveNPAsset(address) {
  if (typeof address !== "string") return null;
  const key = address.toLowerCase();
  const group = addresses.get(key);
  if (group) return Object.freeze({ group, index: null, address: group.address });
  const split = key.lastIndexOf(":");
  const parent = addresses.get(key.slice(0, split));
  const token = key.slice(split + 1);
  if (!parent || !/^[1-9]\d*$/.test(token) || +token > parent.frames.length) return null;
  return Object.freeze({ group: parent, index: +token - 1, address: parent.address + ":" + token });
}

// elapsed is in 60 Hz brush score frames. A numbered frame always holds.
// Classic's animation speed, per-frame duration and ping-pong matter even on
// a 120 Hz display or after a proposal is paused.
export function npFrameIndex({ group, index }, elapsed = 0) {
  if (index !== null) return index;
  const { fps, loop, holds, pingPong, frames } = group;
  if (frames.length < 2 || !fps) return 0;
  const tick = Math.floor(Math.max(0, elapsed) * fps / 60);
  if (holds) {
    const total = holds.reduce((sum, t) => sum + t, 0);
    let t = loop ? tick % total : Math.min(tick, total - 1);
    for (let i = 0; i < holds.length; i++) if ((t -= holds[i]) < 0) return i;
  }
  const period = pingPong ? (frames.length - 1) * 2 : frames.length;
  const at = loop ? tick % period : Math.min(tick, period - 1);
  return at < frames.length ? at : period - at;
}

export function npFrameAddress(selection, elapsed) {
  return selection.group.address + ":" + (npFrameIndex(selection, elapsed) + 1);
}

export function npPaths({ group, index }) {
  return index === null
    ? [...new Set(group.frames.map(f => f.sheet))]
    : [group.frames[index].sheet];
}
