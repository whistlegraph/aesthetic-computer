// Stamp, 24.02.13.15.23
// A basic stamp brush that imports a user's painting.

import { spritePaste } from "../lib/nopaint-construct-sprites.mjs";
import {
  STAMP_SHEETS,
  STAMP_USERS,
  stampAnimations,
} from "../lib/nopaint-stamp-sprites.mjs";

// 🖌️ Brush
function brush({ clear, pen }) {
  clear().stamp("@jeffrey/2024.2.13.15.31.05.635", pen.x, pen.y);
}

// Machine-readable proposal contract beside the real Stamp brush. No Paint 3
// imports this module rather than keeping a second stamp imitation, exactly as
// Box and Line do.
//
// Rotate a recovered sticker once per sprite frame. Walking the destination
// avoids drawing overlapping, scaled boxes for every source pixel. A drag
// reuses the sticker, even when it crosses the edge of the paper.
const stickers = new WeakMap();
function stickerFor(score, sprite, sheet) {
  const cached = stickers.get(score.brush);
  if (cached?.sprite === sprite && cached.sheet === sheet) return cached;
  const { angle, scale, mirrored } = score;
  const a = angle * Math.PI / 180, c = Math.cos(a), s = Math.sin(a);
  const width = Math.ceil((sprite.w * Math.abs(c) + sprite.h * Math.abs(s)) * scale - 1e-8);
  const height = Math.ceil((sprite.h * Math.abs(c) + sprite.w * Math.abs(s)) * scale - 1e-8);
  const pixels = new Uint8ClampedArray(width * height * 4);
  const target = new Uint32Array(pixels.buffer);
  const source = new Uint32Array(sheet.pixels.buffer, sheet.pixels.byteOffset, sheet.width * sheet.height);
  for (let y = 0; y < height; y++) {
    const dy = (y + .5 - height / 2) / scale;
    for (let x = 0; x < width; x++) {
      const dx = (x + .5 - width / 2) / scale;
      const u = Math.floor(sprite.w / 2 + (c * dx + s * dy) * (mirrored ? -1 : 1));
      const v = Math.floor(sprite.h / 2 - s * dx + c * dy);
      if (u >= 0 && u < sprite.w && v >= 0 && v < sprite.h)
        target[y * width + x] = source[(v + sprite.y) * sheet.width + u + sprite.x];
    }
  }
  const ax = (sprite.ox - .5) * sprite.w * scale * (mirrored ? -1 : 1);
  const ay = (sprite.oy - .5) * sprite.h * scale;
  const result = { sheet, sprite, image: { pixels, width, height },
    x: Math.round(width / 2 + ax * c - ay * s), y: Math.round(height / 2 + ax * s + ay * c) };
  stickers.set(score.brush, result);
  return result;
}

// Recovered whole from Construct: the nineteen handles, which of them carry
// looping animations, every crop and origin in `nopaint-stamp-sprites.mjs`, the
// `size` / `direction` / `mirror` parameter names, and the two cues. Where the
// stamp lands, how big it gets, and how far it turns are this contract's own
// reading of a gesture-driven brush — see `source.reconstructed`.
const nopaintProposal = Object.freeze({
  version: 1,
  slug: "stamp",
  label: "Stamp",
  compatible: true,
  assets: STAMP_SHEETS,
  source: Object.freeze({
    actionSheet: "Stamp",
    object: "Stamp",
    users: STAMP_USERS,
    parameters: Object.freeze(["size", "direction", "mirror"]),
    cues: Object.freeze({ place: "stamp - stick", animated: "common - jitter" }),
    // Construct kept StampLastChosenUserNumber so a handle never repeats
    // back-to-back. A seeded, single-shot generate cannot see the last
    // proposal, so the rule is recorded but not enforced.
    lastChosenUserRule: "recovered, not modeled",
    reconstructed: Object.freeze(["placement", "size range", "angle range"]),
    // Construct mirrored on a negative X scale, which paste now reaches by
    // handing grid a per-axis {x, y}.
    mirrorRendering: "negative x scale",
  }),
  generate({ random, width, height, base }) {
    const user = STAMP_USERS[Math.floor(random() * STAMP_USERS.length)];
    const loops = Object.keys(stampAnimations)
      .filter((name) => name.startsWith(`@${user}-a-`));
    const animation = loops.length && random() < .5
      ? loops[Math.floor(random() * loops.length)]
      : `@${user}`;
    const frames = stampAnimations[animation].frames.length;
    // Integer scales up to 8 take paste's nearest-neighbour fast path.
    const scale = 1 + Math.floor(random() * 4);
    return Object.freeze({
      ...base,
      kind: "stamp", width, height,
      user,
      animation,
      index: Math.floor(random() * frames),
      x: Math.floor(random() * width),
      y: Math.floor(random() * height),
      scale,
      angle: Math.floor(random() * 8) * 45,
      mirrored: random() < .5,
      brush: Object.freeze({
        slug: "stamp",
        params: Object.freeze([user]),
        colon: Object.freeze([]),
        parameters: Object.freeze({ animation, scale, frames }),
      }),
    });
  },
  frameKey(score, frame) {
    const { loop, fps } = stampAnimations[score.animation];
    return Math.floor(frame / 15) * 100 + (loop ? Math.floor(frame * fps / 60) % 100 : 0);
  },
  render(api, score, frame = 0) {
    const animation = stampAnimations[score.animation];
    // Stills hold the chosen index; the "-a-N" collections run at their own fps.
    const index = animation.loop
      ? Math.floor(frame * animation.fps / 60) % animation.frames.length
      : score.index;
    const sprite = animation.frames[index];
    // One pixel per quarter second, turning away from the paper's edges.
    const steps = Math.floor(frame / 15), heading = (score.angle + 45) * Math.PI / 180;
    const drift = (n, d, size) => {
      if (!size || size < 2) return n;
      const end = size - 1;
      return end - Math.abs((Math.abs(n + Math.round(steps * d)) % (2 * end)) - end);
    };
    const x = drift(score.x, Math.cos(heading), score.width);
    const y = drift(score.y, Math.sin(heading), score.height);
    const sheet = api.nopaintAssets?.get(sprite.sheet);
    if (sheet?.pixels && score.brush && (score.angle || score.mirrored)) {
      const stamp = stickerFor(score, sprite, sheet);
      api.paste(stamp.image, x - stamp.x, y - stamp.y);
      return;
    }
    if (spritePaste(api, sprite, x, y, score.scale,
      { angle: score.angle, mirrored: score.mirrored })) return;
    api.ink(score.color).box(
      x - sprite.w * sprite.ox * score.scale,
      y - sprite.h * sprite.oy * score.scale,
      sprite.w * score.scale,
      sprite.h * score.scale,
    );
  },
});

export { brush, nopaintProposal };
