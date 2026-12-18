// Shared standalone-piece adapter for No Paint proposal contracts.
import { nudgeProposal, refreshNPPreview, renderNudged } from "./np-nudge.mjs";
import { makeProposal, seededRandom } from "./nopaint-proposals.mjs";

export function createNoPaintBrushPiece(nopaintProposal, metadata) {
  let assets, score, anchor, current, previous;
  let frame = 0, shown = 0, stroke = 0;

  async function boot({ hud, net, gpuFrame }) {
    if (gpuFrame) {
      gpuFrame.paints = true;
      gpuFrame.probe();
    }
    score = null;
    frame = shown = stroke = 0;
    assets = new Map();
    hud?.label?.(nopaintProposal.label);
    await Promise.all((nopaintProposal.assets || []).map(async path => {
      const loaded = await net.preload(path);
      assets.set(path, loaded?.img || loaded);
    }));
  }

  function sim({ needsPaint, system }) {
    if (!system?.nopaint?.is?.("painting")) return;
    // Run the same 60 Hz proposal clock as the picker and np: tool.
    frame += .5;
    if (Number.isInteger(frame)) needsPaint();
  }

  function preview($, pen, start, lift = false) {
    const { buffer } = $.system.nopaint;
    if (!score) {
      frame = shown = 0;
      anchor = start ?? pen;
      previous = null;
      const random = seededRandom(`${nopaintProposal.slug}:${++stroke}:${anchor.x}:${anchor.y}`);
      const base = makeProposal(random, buffer.width, buffer.height);
      score = nopaintProposal.generate({
        random,
        width: buffer.width,
        height: buffer.height,
        base: Object.freeze({ ...base, kind: nopaintProposal.slug }),
      });
    }
    if (!previous || previous.x !== pen.x || previous.y !== pen.y) {
      current = nudgeProposal(score, anchor, pen, buffer);
      previous = { x: pen.x, y: pen.y };
    } else if (lift) return;
    if (!lift) shown = Math.floor(frame);
    $.page(buffer).wipe(255, 255, 255, 0);
    renderNudged(nopaintProposal, { ink: $.ink, paste: $.paste, nopaintAssets: assets }, current, shown);
    refreshNPPreview(buffer);
    $.page($.screen);
  }

  function paint($) {
    const np = $.system.nopaint;
    if (!np.is("painting")) {
      score = null;
      return false;
    }
    if (!np.brush) return false;
    preview($, np.brush, np.startDrag);
    return true;
  }

  function bake($) {
    const { page, paste, screen, system } = $;
    const np = system.nopaint;
    // A whole stroke can arrive in one input batch before paint ever ran.
    if (np.finalEndPoint) preview($, np.finalEndPoint, np.finalStartDrag, true);
    page(system.painting);
    paste(np.buffer);
    page(np.buffer).wipe(255, 255, 255, 0);
    page(screen);
    score = null;
  }

  function meta() {
    return {
      title: metadata.title,
      desc: metadata.desc,
      controls: "hold to preview, drag to nudge, release to keep",
    };
  }

  return Object.freeze({ boot, sim, paint, bake, meta });
}
