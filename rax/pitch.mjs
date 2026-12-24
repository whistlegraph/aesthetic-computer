// ⚾ How a snowball is thrown (2026-12-24, @jeffrey: "make it a nice baseball
// style pitch / make proper animation"). Posed from slow film of pitchers,
// phase by phase: the hands gather and the front knee comes up; the arm goes
// down, back and up behind the head as the chest turns away and the glove
// hand points the way; then the front foot lands, the hips and the chest come
// round BEFORE the arm, the elbow leads and the hand lies back; it lets go
// high and in front; and the arm falls across to the other hip, with the
// chest over the front knee and the back foot up behind.
//
// Holding draws it back as far as the balance, knee up. Letting go plays the
// rest, and the ball leaves when the hand gets there (SNOW.whip), from RELEASE.
const smooth = t => t * t * (3 - 2 * t);

// Where the ball leaves, from the eye: metres ahead, to the right and up.
export const RELEASE = Object.freeze({ ahead: .5, right: .22, up: .13 });

// A pose. lean, tilt, turn: of the trunk, in radians (forward, to the right,
// and opened to the left; closed is less than none). sink: of the hips.
// hand, glove: from their own shoulders [ahead, right, up]. eye, off: the same
// two hands from the eye that sees them. front, back: each ankle from its hip
// [ahead, right, up], with how much of the leg it takes.
const pose = (lean, tilt, turn, sink, hand, glove, eye, off, front, back) => ({ lean, tilt, turn, sink, hand, glove, eye, off, front, back });
const SET = pose(0, 0, 0, 0, [.4, .02, -.02], [.36, .12, -.12], [.5, .27, -.24], [.48, -.26, -.44], [0, 0, -.66, 0], [0, 0, -.66, 0]);
const DRAW = [
  [0, SET],
  // Gathered at the chest, the front knee on its way up.
  [.34, pose(-.05, .02, -.35, .02, [.26, -.12, -.06], [.28, .2, -.06], [.42, .16, -.26], [.42, -.06, -.28], [.16, .1, -.46, .9], [0, 0, -.66, 0])],
  // The hands break: the ball goes down past the hip, the glove out ahead.
  [.66, pose(-.10, .05, -.75, .04, [-.2, .1, -.42], [.46, .02, .02], [.24, .46, -.36], [.52, -.16, -.2], [.26, .12, -.32, 1], [0, 0, -.66, .5])],
  // The balance, held for as long as the button is.
  [1, pose(-.16, .08, -.95, .05, [-.36, .16, .24], [.52, .04, .1], [.12, .44, .1], [.56, -.17, -.12], [.3, .08, -.34, 1], [-.03, 0, -.66, .5])],
];
// Seconds from letting go. The ball leaves at .16.
const WHIP = [
  [0, DRAW[3][1]],
  // The foot is down, the hips have come round, the arm is still behind.
  [.075, pose(.02, .02, -.35, .12, [-.32, .2, .3], [.34, -.06, .02], [.14, .4, .2], [.44, -.24, -.26], [.42, .02, -.6, 1], [-.32, 0, -.56, 1])],
  // The elbow leads and the hand lies back behind the ear.
  [.12, pose(.2, -.06, .12, .13, [-.12, .16, .32], [.16, -.08, -.14], [.2, .33, .24], [.34, -.3, -.4], [.42, .02, -.6, 1], [-.38, 0, -.52, 1])],
  // Away: high, long and out in front.
  [.16, pose(.36, -.12, .38, .13, [.44, -.02, .3], [.02, -.06, -.26], [RELEASE.ahead, RELEASE.right, RELEASE.up], [.28, -.34, -.5], [.4, .02, -.6, 1], [-.4, 0, -.46, 1])],
  // Snapped down across the body.
  [.24, pose(.62, -.14, .62, .14, [.36, -.34, -.26], [-.1, .02, -.3], [.46, -.06, -.3], [.28, -.36, -.56], [.34, .02, -.6, 1], [-.46, .02, -.22, 1])],
  // Over the front knee, the hand by the other hip, the back foot high.
  [.42, pose(.78, -.1, .74, .12, [.1, -.5, -.36], [-.16, .04, -.26], [.36, -.3, -.56], [.3, -.36, -.6], [.24, .02, -.62, 1], [-.44, .04, .02, 1])],
  // And up again.
  [.64, pose(.34, -.04, .3, .05, [.16, -.2, -.42], [.02, .02, -.4], [.42, .0, -.62], [.4, -.3, -.6], [.1, 0, -.66, .8], [-.16, .02, -.5, .8])],
  [.92, pose(0, 0, 0, 0, [.08, .02, -.52], [.08, 0, -.52], [.46, .31, -.6], [.46, -.31, -.6], [0, 0, -.66, 0], [0, 0, -.66, 0])],
];
export const PITCH = Object.freeze({ away: .16, seconds: .92 });

const mix = (a, b, t) => Array.isArray(a) ? a.map((v, i) => v + (b[i] - v) * t) : a + (b - a) * t;
function between(keys, t) {
  let k = 1;
  while (k < keys.length - 1 && keys[k][0] < t) k++;
  const [t0, a] = keys[k - 1], [t1, b] = keys[k], raw = Math.max(0, Math.min(1, (t - t0) / (t1 - t0)));
  // (Through the whip the hand never stops at a pose: only its ends are eased.)
  const u = keys === DRAW || k === 1 || k >= keys.length - 2 ? smooth(raw) : raw, out = {};
  for (const key in a) out[key] = mix(a[key], b[key], u);
  return out;
}
// A light toss is the same throw with less of the body in it.
const eased = (p, k) => { for (const key of ['lean', 'tilt', 'turn', 'sink']) p[key] *= k; p.front[3] *= k; p.back[3] *= k; return p; };

export const drawPose = pull => between(DRAW, pull);
// `drawn` is how far back it was when it was let go. `weight` lets the arms go again at the end.
export function throwPose(seconds, drawn = 1) {
  if (!(seconds >= 0) || seconds >= PITCH.seconds) return null;
  const p = between(WHIP, seconds), k = .35 + .65 * drawn;
  if (drawn < 1 && seconds < .075) { // from where the arm had got to
    const from = between(DRAW, drawn), t = smooth(seconds / .075);
    for (const key in p) p[key] = mix(from[key], p[key], t);
  }
  eased(p, k);
  p.weight = 1 - smooth(Math.max(0, (seconds - .58) / (PITCH.seconds - .58)));
  return p;
}
