import { automatedVisit, visitReferrer, visitSurface } from "./visit-model.mjs";

// Use the page that hosts the prompt, never the iframe's embedding URL.
function referral(win) {
  try {
    const url = new URL(win.top.document.referrer);
    if (url.protocol === "https:" || url.protocol === "http:") return visitReferrer(url.href);
  } catch {}
  return null;
}
export function startRaxAudience(win, { open, socket, send }) {
  let current, seen = false, interacted = false, pending = false, nextCheck = 0;
  const doc = win.document;
  const allowed = () => {
    const nav = win.navigator;
    if (nav.globalPrivacyControl || nav.doNotTrack === "1" || win.doNotTrack === "1") return false;
    try {
      const top = win.top;
      if (top !== win && (win.parent !== top || top.location.origin !== win.location.origin ||
          new URLSearchParams(win.location.search).get("embed") !== "prompt")) return false;
      return [win, top].every(page => !page.acVisitTrackingDisabled && !page.acPACK_MODE &&
        !page.raxRig && visitSurface(page.location.pathname) !== null &&
        !automatedVisit(nav, page.location.search, page.acAutomation === true)) &&
        !new URLSearchParams(win.location.search).has("film");
    } catch { return false; }
  };
  function update(input) {
    const next = socket();
    if (current !== next) { current = next; seen = interacted = pending = false; }
    if (!next || interacted) return;
    if (!open() || doc.visibilityState !== "visible" || !doc.hasFocus() || !allowed()) {
      pending = false;
      return;
    }
    pending ||= input;
    if (seen && !pending) return;
    const referrerHost = !seen && referral(win);
    if (send({ type: "audience", version: 1, interacted: pending, ...(referrerHost && { referrerHost }) })) {
      seen = true;
      interacted = pending;
    }
  }
  const control = e => {
    if (!e.isTrusted || e.repeat || e.target?.closest?.("input,textarea,select,[contenteditable],[data-ac-no-track]")) return;
    update(true);
  };
  for (const event of ["pointerdown", "touchstart", "keydown", "wheel"]) win.addEventListener(event, control, true);
  // Reuse the world's controller samples. Avoid polling browser settings or
  // doing any telemetry work per frame after the connection has qualified.
  return (pads, xr) => {
    const next = socket();
    if (!next || (current === next && interacted)) return;
    const deliberate = xr ? xr.jump || xr.viewPress || xr.walkPinch || xr.rays.some(ray => ray.down) ||
      Math.abs(xr.fwd) > 0.5 || Math.abs(xr.right) > 0.5 :
      Array.from(pads || []).some(pad => pad?.buttons.some((b, i) => i !== 9 && b.pressed) ||
        pad?.axes.slice(0, 4).some(axis => Math.abs(axis) > 0.5));
    if (deliberate) update(true);
    else if (current !== next || ((!seen || pending) && win.performance.now() >= nextCheck)) {
      nextCheck = win.performance.now() + 500;
      update(false);
    }
  };
}
