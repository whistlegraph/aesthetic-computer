// No Paint library. Drag to position a stamp, hold to preview a loop or
// a generated brush, release to add one step to the shared AC painting.
import { isNPSource, loadNPSource, npMark, paintNPMark } from "../lib/np-source.mjs";
import { refreshNPPreview } from "../lib/np-nudge.mjs";

export const system = "nopaint";
let source, selected, address, tick, scale, mirrored, last, proposal, gesture;

export async function boot(api) {
  const { colon, params, hud, needsPaint, gpuFrame } = api;
  if (gpuFrame) {
    gpuFrame.paints = true;
    gpuFrame.probe();
  }
  source = last = proposal = null;
  tick = gesture = 0;
  address = colon.length ? "np:" + colon.join(":") : "np:@jeffrey:stamp";
  scale = Number(params[0] ?? 1);
  mirrored = params[1] === "mirror";
  if (params.length > (mirrored ? 2 : 1) || !Number.isFinite(scale) || scale < .05 || scale > 16) {
    hud.label("np • scale .05–16");
    return;
  }
  try {
    if (isNPSource(address)) {
      source = await loadNPSource(address, api);
      address = source.address;
      selected = source.index ?? (source.group.fps ? null : 0);
      if (!params.length && source.group.kind === "painting") {
        const { width, height } = api.system.painting;
        const { w, h } = source.group.frames[0];
        scale = Math.min(1, width / (2 * w), height / (2 * h));
      }
    } else {
      const { prepareNPBrush } = await import("../lib/np-brushes.mjs");
      proposal = await prepareNPBrush(address, api);
      if (params.length) throw Error("Scale applies to stamps");
    }
    showSelection(hud);
  } catch (error) {
    source = proposal = null;
    hud.label("np • unavailable");
    console.warn("No Paint library", error.message);
  }
  needsPaint();
}

function showSelection(hud) {
  const value = source?.index === null && selected !== null ? address + ":" + (selected + 1) : address;
  hud.label(value + (source && (scale !== 1 || source.group.kind === "painting" || mirrored) ? " " + Number(scale.toFixed(3)) : "") + (mirrored ? " mirror" : ""));
}

export function act({ event, system, hud, needsPaint }) {
  if (!source || system.nopaint.is("painting")) return;
  const step = event.is("keyboard:down:arrowleft") ? -1 : event.is("keyboard:down:arrowright") ? 1 : 0;
  if (step && source.index === null) {
    const count = source.group.frames.length;
    selected = ((selected ?? 0) + count + step) % count;
  } else if (event.is("keyboard:down:[")) scale = Math.max(.05, scale / 2);
  else if (event.is("keyboard:down:]")) scale = Math.min(16, scale * 2);
  else if (event.is("keyboard:down:m")) mirrored = !mirrored;
  else if (event.is("keyboard:down:space") && source.index === null && source.group.fps) selected = null;
  else return;
  showSelection(hud);
  needsPaint();
}

export function sim({ needsPaint, system }) {
  if (!system.nopaint.is("painting")) {
    tick = 0;
    if (system.nopaint.buffer) system.nopaint.buffer.replacesPainting = false;
    last = null;
    return;
  }
  if (proposal || (source && selected === null)) {
    // AC sim runs at 120 Hz, Construct scores use a 60 Hz time base.
    tick += .5;
    if (Number.isInteger(tick)) needsPaint();
  }
}

export function brush(api) {
  if (!source && !proposal) return;
  const { page, system: { nopaint, painting } } = api;
  const pen = api.lift ? nopaint.finalEndPoint : nopaint.brush;
  if (!pen) return;
  const { x, y } = pen;
  if (source) {
    // Keep the displayed animation frame even if release arrives between ticks.
    const at = api.lift && last ? last.tick : Math.floor(tick);
    if (!api.lift && last?.x === x && last?.y === y && last.tick === at) return;
    const mark = npMark(source, at, { x, y, scale, mirrored, index: selected });
    if (!last || last.mark.frame !== mark.frame || x !== last.x || y !== last.y) {
      page(nopaint.buffer).wipe(0, 0);
      paintNPMark(api, source, mark);
      refreshNPPreview(nopaint.buffer);
    }
    last = { x, y, tick: at, mark };
    return;
  }
  if (!last) {
    const start = (api.lift ? nopaint.finalStartDrag : nopaint.startDrag) ?? pen;
    const seed = `${address}:${++gesture}:${start.x}:${start.y}`;
    last = proposal.start(painting, seed);
    last.anchor = { x: start.x, y: start.y };
  }
  const changed = x !== last.x || y !== last.y;
  if (api.lift && last.presented && !changed) return;
  if (changed) {
    proposal.nudge(last, last.anchor, pen, painting);
    last.x = x;
    last.y = y;
  }
  if (!changed && last.presented) {
    const at = Math.floor(tick), key = proposal.contract.frameKey;
    if (last.tick === at || (key && key(last.score, at) === key(last.score, last.tick))) return;
  }
  nopaint.buffer.replacesPainting = Boolean(last.effect);
  page(nopaint.buffer).wipe(0, 0);
  if (!api.lift || !last.presented) last.tick = Math.floor(tick);
  proposal.preview(api, last, last.tick);
  refreshNPPreview(nopaint.buffer);
}

export function bake({ paste, system: { painting, nopaint } }) {
  if (!last) return;
  nopaint.buffer.replacesPainting = false;
  if (last.composite) painting.pixels.set(last.composite);
  else paste(nopaint.buffer);
  // A picture's default scale depends on canvas dimensions. Keep 1 explicit.
  const explicitScale = scale !== 1 || mirrored || source?.group.kind === "painting";
  const label = source ? last.mark.frame + (explicitScale ? "~" + scale : "") + (mirrored ? "~mirror" : "") : address;
  last = null;
  tick = 0;
  return { label };
}

export function meta() {
  return {
    title: "No Paint",
    desc: "Paint with a No Paint brush, sprite, or AC painting.",
    example: "np:@jeffrey:stamp:7 3",
    params: "np:@artist:stamp[:n], np:@artist:loop:n[:frame], np:sprite:object:n[:frame], np:ac:painting:code[:loop[:step]], np:brush. Stamps accept a scale and optional mirror",
    controls: "hold to preview, drag to nudge, release to keep",
    keys: "left and right select a frame, space resumes a loop, [ and ] change scale, M mirrors",
  };
}
