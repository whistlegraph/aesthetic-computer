// The wheel as plain travel, the way Rax reads it: nothing on the page scrolls.
// Each delta is so many pixels for `move`, and a short silence is the hand
// letting go. (Until 2026-12-25 a native scroll range of a million pixels stood
// under the canvas so the browser would send `scrollend`. iPhones carried it
// too, with no wheel to use it, and Safari ran out of memory there.)
const GAP = 180; // ms without a delta before the gesture is over
export function mimeWheel(move, end) {
  let enabled = false, held = false, timer = 0;
  function finish(cancel) {
    clearTimeout(timer);
    if (!held) return;
    held = false;
    end(cancel);
  }
  addEventListener("wheel", e => {
    if (!enabled || e.ctrlKey || Math.abs(e.deltaX) > Math.abs(e.deltaY)) return;
    // Where the browser says the fingers have lifted, the coast is not travel.
    if (e.momentum) return finish(false);
    if (e.deltaY) {
      held = true;
      move(e.deltaY * (e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? innerHeight : 1));
    }
    if (!held) return;
    clearTimeout(timer);
    timer = setTimeout(finish, GAP, false);
  }, { capture: true, passive: true });
  addEventListener("pagehide", () => finish(true));
  return on => {
    if (enabled === on) return;
    finish(true);
    enabled = on;
  };
}
