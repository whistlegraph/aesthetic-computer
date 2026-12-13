// A strand spans the graph, pinned at both ends. Time and pitch share the
// same curve, turned ninety degrees so a diagonal pull can bend both.
function paintStrand(ink, along, across, gripFraction, deflection, vertical, home = .5) {
  if (along < 3 || across < 3) return;
  const end = along - 1, mid = Math.min(across - 1, Math.max(0, Math.floor(across * home)));
  const pull = Math.min(across - 1, Math.max(0, mid + Math.round(deflection * across))) - mid;
  const stroke = (alpha) => vertical ? ink(101, 220, 238, alpha) : ink(255, 163, 207, alpha);
  if (!pull) {
    if (vertical) stroke(100).line(mid, 0, mid, end);
    else stroke(186).line(0, mid, end, mid);
    return;
  }
  const grip = Math.max(1, Math.min(end - 1, Math.round(gripFraction * end)));
  for (const edge of [0, end]) {
    let x = edge, y = mid;
    for (let i = 1; i <= 12; i++) {
      const t = i / 12;
      const nextX = Math.round(edge + (grip - edge) * t);
      const nextY = mid + Math.round(pull * t * (2 - t));
      if (vertical) {
        ink(19, 39, 48, 155).line(y + 1, x, nextY + 1, nextX);
        stroke(240).line(y, x, nextY, nextX);
      } else {
        ink(45, 19, 43, 155).line(x, y + 1, nextX, nextY + 1);
        stroke(240).line(x, y, nextX, nextY);
      }
      x = nextX; y = nextY;
    }
  }
}

export function paintPitchString(ink, width, height, gripFraction, semitones) {
  paintStrand(ink, width, height, gripFraction, -.44 * Math.max(-1, Math.min(1, semitones / 12)), false);
}

export function paintTimeString(ink, width, height, gripFraction, rate, home = 1) {
  const delta = home - rate;
  const pull = Math.sign(delta) * -Math.expm1(-1.7 * Math.abs(delta));
  paintStrand(ink, height, width, gripFraction, pull * .44, true);
}

export function paintTapeStrings(ink, width, height, x, y, dx, dy) {
  // The two bowed strands meet at the same physical point under the hand.
  paintStrand(ink, height, width, y + dy, dx, true, x);
  paintStrand(ink, width, height, x + dx, dy, false, y);
}

export function releasedTimeString(release, now, errorMs) {
  const t = Math.max(0, (now - release.at) / 1000);
  if (release.error === undefined && Number.isFinite(errorMs) && Math.abs(errorMs) > 2) release.error = errorMs;
  if (release.error !== undefined && Number.isFinite(errorMs)) {
    return Math.max(-.35, Math.min(1, errorMs / release.error));
  }
  // If the release was already in phase, let the visible tension dissipate.
  return t < .85 ? Math.exp(-8*t) * (Math.cos(12*t) + 2/3*Math.sin(12*t)) : 0;
}
