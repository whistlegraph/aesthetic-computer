// Only explicit proposal contracts may enter the picker. The AC harness
// supplies these contracts just ink, paste and decoded sheets at render time.
import { nopaintProposal as line } from "../disks/line.mjs";
import { nopaintProposal as box } from "../disks/box.mjs";
import { nopaintProposal as bubbles } from "../disks/bubbles.mjs";
import { nopaintProposal as darkWindow } from "../disks/dark-window.mjs";
import { nopaintProposal as walker } from "../disks/walker.mjs";
import { nopaintProposal as stamp } from "../disks/stamp.mjs";
import { nopaintProposal as frame } from "../disks/frames.mjs";
import { nopaintProposal as caterpillar } from "../disks/caterpillar.mjs";
import { nopaintProposal as softy } from "../disks/softy.mjs";
import { nopaintProposal as wafer } from "../disks/wafer.mjs";
import { nopaintProposal as gridWorm } from "../disks/grid-worm.mjs";
import { nopaintProposal as triangle } from "../disks/triangle.mjs";
import { nopaintProposal as ellipse } from "../disks/ellipse.mjs";
import { nopaintProposal as rainbow } from "../disks/rainbow.mjs";
import { nopaintProposal as breathe } from "../disks/breathe.mjs";
import { nopaintProposal as vignette } from "../disks/vignette.mjs";
import { nopaintProposal as aura } from "../disks/aura.mjs";
import { nopaintProposal as build } from "../disks/build.mjs";
import { nopaintProposal as banner } from "../disks/banner.mjs";
import { nopaintProposal as bits } from "../disks/bits.mjs";
import { nopaintProposal as shape } from "../disks/shape.mjs";
import { blur, noise, wipe } from "./np-effects.mjs";
import { recoveredConstructTransforms } from "./nopaint-construct-transforms.mjs";
import { makeProposal, seededRandom } from "./nopaint-proposals.mjs";
import { renderNudged, nudgeProposal } from "./np-nudge.mjs";
import { pixelPreview } from "./np-motion.mjs";
import { isNPSource, loadNPSource, sourceProposal } from "./np-source.mjs";

const shared = [aura, banner, box, breathe, bubbles, build, caterpillar, darkWindow, ellipse,
  frame, gridWorm, line, rainbow, softy, stamp, triangle, vignette, wafer, walker];
export const npBrushes = Object.freeze([...shared, blur, noise, wipe, ...recoveredConstructTransforms]);
export const acBrushes = Object.freeze([bits, shape]);
export const npBrushAddress = brush => acBrushes.includes(brush)
  ? "ac:" + brush.slug : "np:" + (brush === box ? "box" : brush.slug);
const byAddress = new Map([...npBrushes, ...acBrushes].map(brush => [npBrushAddress(brush), brush]));

// AC spellings for the same owners. Local AC tools called blur and noise
// have different gestures, so only their np: counterparts are in the mix.
for (const brush of shared) {
  const piece = brush === box ? "box" : brush === frame ? "frames" : brush.slug;
  byAddress.set("ac:" + piece, brush);
}

export function findNPBrush(address) {
  return byAddress.get(address.replace(/^np:ac:/, "ac:")) ?? null;
}

export async function prepareNPBrush(address, api, cache = new Map()) {
  const contract = isNPSource(address)
    ? sourceProposal(await loadNPSource(address, api, { cache }))
    : findNPBrush(address);
  if (!contract?.compatible || contract.version !== 1) throw Error("Unknown brush");
  const assets = new Map();
  await Promise.all((contract.assets || []).map(async path => {
    if (!cache.has(path)) cache.set(path, api.net.preload(path));
    const image = await cache.get(path);
    const decoded = image?.img || image;
    if (!decoded?.pixels?.length) throw Error("No Paint sheet unavailable");
    assets.set(path, decoded);
  }));
  const catalog = [{ name: contract.slug, weight: 1 }];
  return {
    contract, assets,
    start(painting, seed) {
      const { width, height } = painting;
      const random = seededRandom(seed);
      const base = makeProposal(random, width, height, catalog);
      const score = contract.generate({ random, width, height, base });
      const effect = pixelPreview(contract, score, painting);
      const composite = effect?.sample(score);
      return { score, composite, original: score, full: composite, effect, frame: 0, presented: false };
    },
    nudge(state, from, to, painting) {
      state.score = nudgeProposal(state.original, from, to, painting);
      if (state.effect) state.composite = !state.frame && state.score === state.original ? state.full :
        state.effect.sample(state.score, state.frame);
    },
    preview({ ink, paste, flatten, system }, state, tick) {
      if (state.effect) {
        state.frame = tick;
        state.composite = state.effect.sample(state.score, tick);
        flatten();
        system.nopaint.buffer.pixels.set(state.composite);
      } else {
        renderNudged(contract, { ink, paste, nopaintAssets: assets }, state.score, tick);
      }
      state.presented = true;
    },
  };
}
