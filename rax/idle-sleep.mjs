// 🌙 Idle sleep: the room under an up prompt turns slowly, then holds
// its last picture once nobody has moved for `quiet` ms. Each frame the
// projector walks every triangle in the room, a quarter of a core a window
// (2026-12-12, @jeffrey: "does rax have a kind of sleep or standby mode so it
// doesnt have a high runtime cost"), and four prompts in a split stood at
// 20 fps. A held picture costs nothing. `wake` (a pointer over the prompt, a
// word from the host, a change in the room) brings the turn straight back.
export function idleSleep({ quiet = 4000 } = {}) {
  let wokeAt = null, slept = false;
  return {
    wake(now) { wokeAt = now; slept = false; },
    get slept() { return slept; },
    // `parked`: the paper is up and still. `busy`: the room is still being built or shown.
    asleep(now, { parked, busy }) {
      if (wokeAt === null || !parked || busy) { wokeAt = now; slept = false; return false; }
      slept = now - wokeAt >= quiet;
      return slept;
    },
  };
}

// Keep the live room moving under Prompt. The cold preview also sleeps
// once quiet. Neither limit applies to the prompt's own frame loop.
export const PAPER_FPS = 15, BACKGROUND_PAPER_FPS = 6;

// Carry fractional display frames across draws. After a stall, start
// from the current frame without replaying missed draws.
export function livePaperPacer() {
  let due = 0, interval = 0;
  return (now, ceiling) => {
    const step = 1000 / ceiling;
    if (step !== interval || now - due >= step) due = now;
    interval = step;
    if (now + 0.5 < due) return false;
    due += step;
    return true;
  };
}
