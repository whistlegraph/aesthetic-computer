// The worker recognizes a swipe after the native event. Replay the latest
// sample on handoff, including a lift that already happened on a quick swipe.
export function sheetPointer(position = e => e.clientY) {
  let id, start, distance = 0, ended, follow;
  const capture = { capture: true, passive: true };
  addEventListener("pointerdown", e => {
    if (!e.isPrimary) return;
    follow?.(distance, "pointercancel");
    id = e.pointerId;
    start = position(e);
    distance = 0;
    ended = follow = undefined;
  }, capture);
  for (const type of ["pointermove", "pointerup", "pointercancel"]) {
    addEventListener(type, e => {
      if (e.pointerId !== id || ended) return;
      distance = position(e) - start;
      if (type !== "pointermove") ended = type;
      follow?.(distance, ended);
      if (ended) follow = undefined;
    }, capture);
  }
  return callback => {
    if (start === undefined || follow) return;
    follow = callback;
    follow(distance, ended);
    if (ended) follow = undefined;
  };
}
