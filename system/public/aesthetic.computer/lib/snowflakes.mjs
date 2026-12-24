// ❄️ Snowflakes: a few flakes drifting down behind a page, for the prompt and
// the Laer Klokken room. Like the weather in lib/sky-fx.mjs they keep no
// state: a flake's place is a function of its number and the time.

const hash = (i, s) => { const v = Math.sin(i * 12.9898 + s * 78.233) * 43758.5453; return v - Math.floor(v); };

// Far to near: a mote, a small star, a crystal with branched arms.
const FLAKES = [
  [[0, 0]],
  [[0, 0], [-1, 0], [1, 0], [0, -1], [0, 1]],
  [[0, 0], [-1, -1], [1, -1], [-1, 1], [1, 1], [-2, 0], [2, 0], [0, -2], [0, 2], [-3, 0], [3, 0], [0, -3], [0, 3], [-2, -2], [2, -2], [-2, 2], [2, 2]],
];

export const SNOW_FRAME_MS = 66; // Soon enough for a fall this slow.

export function paintSnowflakes({ ink, screen: { width: w, height: h } }, color, { top = 0, alpha = 150 } = {}, t = performance.now() / 1000) {
  const count = Math.max(10, Math.min(36, Math.round((w * h) / 7000)));
  const span = h - top + 8; // Each flake enters and leaves whole.
  for (let i = 0; i < count; i++) {
    const near = hash(i, 1), kind = near > 0.75 ? 2 : near > 0.4 ? 1 : 0;
    const fallen = hash(i, 2) * span + t * (6 + near * 12);
    const lap = Math.floor(fallen / span); // A new column on every fall.
    const x = Math.round(hash(i + lap * 37, 3) * w + Math.sin(t * 0.7 + i) * 5);
    const y = Math.round(top - 4 + fallen - lap * span);
    const a = Math.round(alpha * (0.5 + near * 0.5));
    for (const [dx, dy] of FLAKES[kind]) if (y + dy >= top) ink(...color, a).box(x + dx, y + dy, 1, 1);
  }
}
