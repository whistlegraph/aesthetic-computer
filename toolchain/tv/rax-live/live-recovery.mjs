// Keep release tracking running, but don't send the player's notice to the
// broadcast HUD. The expression can span lines and changes between releases.
export function hideCameraNotice(source) {
  const key = /^(\s*)wire:(?= )/gm;
  if (source.match(key)?.length !== 1) throw Error("Rax notice field changed");
  return source.replace(key, "$1offAirWire:");
}

// The encoder clock must run even while Chrome is navigating or unresponsive.
export function stageRecovery(start) {
  let checked = start,
    lostAt = null,
    stableAt = null,
    retryAt = 0,
    retries = 0;
  let firstFrame = 0;
  function lose(now) {
    stableAt = null;
    if (lostAt !== null) return;
    lostAt = now;
    retries = 0;
    retryAt = now + 8000;
  }
  return {
    lose,
    get missing() {
      return lostAt !== null;
    },
    get since() {
      return lostAt;
    },
    sample(now, ready, frames) {
      checked = now;
      if (!ready) return lose(now);
      if (lostAt === null) return;
      if (stableAt === null) {
        stableAt = now;
        firstFrame = frames;
      }
      // Age out even a full queue of loading frames before cutting back.
      if (now - stableAt >= 350 && frames - firstFrame >= 8) {
        lostAt = null;
        stableAt = null;
      }
    },
    tick(now, lastFrame) {
      if (now - checked > 650 || now - lastFrame > 650) lose(now);
    },
    retry(now) {
      if (lostAt === null || now < retryAt || stableAt !== null) return false;
      retryAt = now + Math.min(30000, 15000 * ++retries);
      return true;
    },
    // Reverse smoothly at each end instead of freezing or jumping on a loop.
    index(frameNumber, length) {
      if (length < 2) return 0;
      const edge = length - 1;
      const i = frameNumber % (2 * edge);
      return Math.min(i, 2 * edge - i);
    },
  };
}

// An update can interrupt an in-flight module fetch. Reject the incomplete
// document and let the stage retry instead of crashing the video process.
export function cameraRoute(page, pattern, handler) {
  return page.route(pattern, async (route) => {
    try {
      await handler(route);
    } catch {
      console.warn("Rax camera module unavailable", pattern);
      await route.abort().catch(() => {});
    }
  });
}
