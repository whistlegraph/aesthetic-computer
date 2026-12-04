// The curtain reserves its commit slot. An open Rax paints into its clock row.
// The host keeps the same badge visible over a reel or a sleeping piece.
import { badgeHeight, badgeWidth, createVersionBadge, updateLabel } from "./release-badge.mjs?v=hash-2";
import { placeMarker } from "./hud-pack.mjs";

export function createRolloutOverlay() {
  const paint = createVersionBadge();
  const badge = document.createElement("a");
  badge.href = "/commits";
  badge.style.cssText = "position:fixed;line-height:0;z-index:2147483647;top:env(safe-area-inset-top,0px);right:env(safe-area-inset-right,0px)";
  const canvas = document.createElement("canvas");
  canvas.height = badgeHeight;
  canvas.style.cssText = "display:block;position:static;image-rendering:pixelated";
  canvas.setAttribute("aria-hidden", "true");
  badge.append(canvas);
  const ctx = canvas.getContext("2d");
  const reduced = matchMedia("(prefers-reduced-motion: reduce)");
  let state, timer;

  function draw() {
    const sheet = window.acMimeSheet?.up ? "mime" : window.acRaxSheet?.up ? "rax" : null;
    const frame = sheet ? document.querySelector('iframe[title="' + sheet + '"]') : null;
    const guest = frame?.contentDocument?.defaultView;
    if (sheet === "rax" && guest?.acReleasePainted === state) {
      badge.style.visibility = "hidden";
      return;
    }
    const view = guest || window;
    const grid = view.acFrameGrid;
    const scale = Math.max(1, Math.round(grid?.pixel || 2));
    const w = canvas.width * scale, h = badgeHeight * scale;
    canvas.style.width = w + "px";
    canvas.style.height = h + "px";
    const frameBox = frame && frame.getBoundingClientRect();
    const ox = frameBox?.left || 0, oy = frameBox?.top || 0;
    const layout = view.acReleaseLayout;
    const regions = [];
    function collect(doc, left, top) {
      for (const el of doc.querySelectorAll('a[href], button, select, input:not([type=hidden]), [role=button], [data-type=reel-meter]')) {
        if (el === badge || getComputedStyle(el).visibility === "hidden") continue;
        const r = el.getBoundingClientRect();
        if (r.width && r.height && r.width < innerWidth && r.height < innerHeight)
          regions.push({ x: left + r.left, y: top + r.top, w: r.width, h: r.height });
      }
    }
    collect(document, 0, 0);
    if (guest) collect(guest.document, ox, oy);
    function project(r) {
      return { x: ox + grid.left + r.x * grid.pixel, y: oy + grid.top + r.y * grid.pixel,
        w: r.w * grid.pixel, h: r.h * grid.pixel };
    }
    if (grid) {
      for (const r of layout?.regions || []) regions.push(project(r));
      if (view.acReleaseMeter) {
        const [x, y, w, h] = view.acReleaseMeter;
        regions.push(project({ x: x * grid.width, y: y * grid.height, w: w * grid.width, h: h * grid.height }));
      }
    }
    const slot = layout?.slot && grid && project(layout.slot);
    // Fixed top/right carry the platform's safe-area insets. Translate the
    // anchor from there so rotations and display cutouts also move the badge.
    const style = getComputedStyle(badge);
    const right = parseFloat(style.right) || 0, top = parseFloat(style.top) || 0;
    const x = slot ? Math.round(slot.x + slot.w - w) : innerWidth - right - 6 * scale - w;
    const y = slot ? Math.round(slot.y) : top + 6 * scale;
    const pos = placeMarker(innerWidth - right, innerHeight - top, {x, y: y - top, w, h},
      regions.map(r => ({ ...r, y: r.y - top })), 2);
    badge.style.visibility = pos ? "visible" : "hidden";
    if (!pos) return;
    badge.style.transform = 'translate(' + (pos.x - (innerWidth - right - w)) + 'px,' + pos.y + 'px)';
    paint({ text: state.text, hash: state.hash, dark: layout?.dark ?? true, time: reduced.matches ? 0 : performance.now() },
      (x, y, w, h, color) => {
        ctx.fillStyle = "#" + color.toString(16).padStart(6, "0");
        ctx.fillRect(x, y, w, h);
      });
  }

  return function show(phase, label = "", hash = "") {
    clearInterval(timer);
    if (!phase) {
      state = window.acReleaseUpdate = null;
      badge.remove();
      return;
    }
    const text = updateLabel(phase, label);
    state = window.acReleaseUpdate = { phase, label, text, hash };
    canvas.width = badgeWidth(text);
    const title = ["Version", text, hash].filter(Boolean).join(" ");
    badge.setAttribute("aria-label", title + ". View commits");
    badge.title = title;
    if (!badge.isConnected) document.body.append(badge);
    draw();
    timer = setInterval(draw, 100);
  };
}
