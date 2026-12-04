// AC paints into a stationary canvas. Give wheel input a real native scroll
// range so the browser also sends scrollend on a slow lift with no inertia.
// Only the empty range moves. The canvas and all pointer targets stay put.
export function mimeWheel(move, end) {
  // A browser without a gesture-end signal keeps the existing pen and key
  // navigation. Starting a wheel drag there would leave it held indefinitely.
  if (!("onscrollend" in document)) return () => {};
  const root = document.documentElement;
  const style = document.createElement("style");
  style.textContent = `
    html.ac-mime-wheel { overflow: hidden scroll; overscroll-behavior: none; scrollbar-width: none }
    html.ac-mime-wheel::-webkit-scrollbar { display: none }
    html.ac-mime-wheel::after { content: ""; display: block; height: 1048576px; pointer-events: none }
    html.ac-mime-wheel > body { position: fixed; inset: 0; margin: 0; overflow: clip; overscroll-behavior-y: auto !important }
  `;
  document.head.append(style);
  const midpoint = 524288;
  let enabled = false, inertial = false, baseline = 0, translated = false;
  function center() {
    window.scrollTo({ top: midpoint, behavior: "instant" });
    baseline = window.scrollY;
    translated = false;
  }
  addEventListener("wheel", e => {
    if (!enabled || e.ctrlKey || Math.abs(e.deltaX) > Math.abs(e.deltaY)) return;
    if (e.momentum) {
      if (!inertial) end(false);
      inertial = true;
      return;
    }
    inertial = false;
    const unit = e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? innerHeight : 1;
    if (e.deltaY) move(e.deltaY * unit);
  }, { capture: true, passive: true });
  document.addEventListener("scroll", () => {
    if (enabled && window.scrollY !== baseline) translated = true;
  }, { passive: true });
  document.addEventListener("scrollend", () => {
    if (!enabled || (!translated && window.scrollY === baseline)) return;
    baseline = window.scrollY;
    translated = false;
    // The browser may latch the scroll to the host even when the iframe
    // received the wheel event. End either owner through the sheet protocol.
    end(false);
    if (Math.abs(baseline - midpoint) > midpoint / 2) center();
  });
  addEventListener("pagehide", () => { if (enabled) end(true); });
  return on => {
    if (enabled === on) return;
    if (enabled) end(true);
    enabled = on;
    inertial = false;
    root.classList.toggle("ac-mime-wheel", on);
    if (on) center();
  };
}
