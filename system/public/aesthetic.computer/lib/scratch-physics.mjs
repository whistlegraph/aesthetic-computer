export const SCRATCH_SECONDS_PER_SCREEN = 1.75;

// Per-second coefficients shared by the sample-clock spring and its
// display fallback when a deck has no audio voice.
export const TIME_STIFFNESS = 900;
export const TIME_DAMPING = 34;

// Stample adds this signed amount to a voice's running rate for each
// logical pixel the material travels. No movement leaves that rate intact.
export function stampleRateShift(deltaPixels) {
  return -.03 * deltaPixels;
}

// Keep small bends precise, reaching the full linear gain with a continuous
// slope at the edge of the fine-control range.
function fineTravel(delta, range) {
  const t = Math.min(1, Math.abs(delta) / range);
  return delta * (.1 + .9 * t * (2 - t));
}

// Signed position from the middle of the pane or stick. The edges are ±1.
// A wheel can continue past the edge over several scrolls.
export function tapeTransportRate(position) {
  return Math.max(-24, Math.min(24, fineTravel(3 * position, 1)));
}

export function scratchProgressDelta(
  deltaX,
  screenWidth,
  tapeDuration,
  secondsPerScreen = SCRATCH_SECONDS_PER_SCREEN,
) {
  if (!(screenWidth > 0) || !(tapeDuration > 0)) return 0;
  return (deltaX / screenWidth) * (secondsPerScreen / tapeDuration);
}

export function scratchRateFromMotion(
  deltaX,
  deltaSeconds,
  screenWidth,
  secondsPerScreen = SCRATCH_SECONDS_PER_SCREEN,
) {
  if (!(deltaSeconds > 0) || !(screenWidth > 0)) return 0;
  return (deltaX / screenWidth) * (secondsPerScreen / deltaSeconds);
}

export function directionalCruiseTarget(rate, motion = 0) {
  const signal = Math.abs(motion) > 0.01 ? motion : rate;
  return signal < 0 ? -1 : 1;
}

// A 35 ms response keeps release momentum consistent across pointer sample rates.
export function smoothScratchRate(previous, measured, elapsedSeconds) {
  return easeRateToward(previous, measured, Math.exp(-elapsedSeconds / 0.035));
}

export function easeRateToward(rate, target, retention) {
  return target + (rate - target) * retention;
}


// Ignore a little off-axis drift, while letting a deliberate diagonal
// engage both controls. Pointer gestures latch each axis until lift.
export function crossedBendThreshold(delta, other, minimum = 0) {
  return Math.abs(delta) > Math.max(minimum, Math.abs(other) * .25);
}
