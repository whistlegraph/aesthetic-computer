// Only a continuous series of affirmative, authenticated Origin samples
// starts a show. A silent socket must never re-arm a timed-out show.
export function followPlay({ startMs = 5000, graceMs = 15000, limitMs = 7200000 } = {}) {
  let last = -Infinity, playing = false, since = null, away = null;
  let started = null, hold = null;

  function sample(active, now) {
    if (now - last > 3500 || active !== playing) {
      since = active ? now : null;
      if (!active && (playing || away === null)) away = now;
    }
    if (active) away = null;
    else if (away === null) away = now;
    last = now;
    playing = active;
  }

  function mode(enabled, now) {
    if (!enabled) hold = 'paused';
    else if (started === null) {
      hold = null;
      since = playing ? now : null;
    }
  }

  function step(now) {
    const fresh = now - last <= 3500;
    if (started !== null) {
      if (now - started >= limitMs && !hold) hold = 'limit';
      if (hold || now - (away ?? last) >= graceMs) {
        started = null;
        since = null;
        return 'stop';
      }
    } else {
      if (hold !== 'paused' && fresh && away !== null && now - away >= graceMs) hold = null;
      if (!hold && fresh && playing && since !== null && now - since >= startMs) {
        started = now;
        return 'start';
      }
    }
    return null;
  }

  return {
    sample, mode, step,
    block(reason) { if (hold !== 'paused') hold = reason; },
    present: now => playing && now - last <= 3500,
    startIn: now => started === null && !hold && playing && since !== null && now - last <= 3500
      ? Math.max(0, startMs - (now - since)) : null,
    stopIn: now => Math.max(0, graceMs - (now - (away ?? last))),
    get active() { return started !== null && !hold; },
    get phase() { return hold ?? 'armed'; },
  };
}
