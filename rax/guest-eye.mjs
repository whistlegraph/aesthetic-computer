// 👁️ The guest's golden eye, one source for its colours: the room's model
// (spectator-models.mjs `drawGuestEye`) rings the sphere with these stops, and
// a flat page (the pairing badge, Auth0's sign-in) paints it as pixels from the
// same ones (2026-12-14, @jeffrey: "the auth- pairing screen still uses old
// drone icon"). Angles are from the eye's axis, in radians; past the last ink
// the ball is gold metal.
export const EYE_STOPS = [
  [0, 0x100e24], [.27, 0x080619], [.32, 0x21143b],
  [.33, 0x005e79], [.42, 0x25f2dd], [.53, 0x027698], [.55, 0x132039],
  [.59, 0xfffce0], [.65, 0xffeab3], [.68, 0x632608], [.72, 0xffa60a],
];
const METAL = [
  [-1, 0xfff597], [-.86, 0xffac0d], [-.61, 0x9d3b05], [-.32, 0xffba12],
  [-.16, 0xffdc48], [-.04, 0x9b4207], [.04, 0x672308], [.15, 0xec8105],
  [.38, 0xffbd0b], [.69, 0xffe253], [.9, 0xfff7ae], [1, 0xfffcdf],
];

// The gold at a point on the unit ball, lit from the upper left.
export function eyeGold(x, y, z) {
  const h = Math.min(1, y * .95 - x * .27 + z * .14);
  let i = 1;
  while (METAL[i][0] < h) i++;
  const [low, a] = METAL[i-1], [high, b] = METAL[i];
  const t = (h - low) / (high - low);
  const shine = Math.pow(Math.max(0, -.59*x + .48*y + .65*z), 32);
  const channel = shift => {
    const c = ((a >> shift) & 255) * (1-t) + ((b >> shift) & 255) * t;
    return Math.round(c + (255-c) * shine);
  };
  return (channel(16) << 16) | (channel(8) << 8) | channel(0);
}

// The two catchlights on the front of the ball.
export const eyeGlint = (x, y, z) =>
  z > .9 && (Math.hypot(x + .19, y - .19) < .115 || Math.hypot(x - .23, y + .14) < .05);

// The eye seen from the front as `size` by `size` pixels, with a dark rim so it
// reads on a light page as well as a dark one: [x, y, ink] from the top left.
export function guestEyeSprite(size = 10) {
  const pixels = [], rim = 0x10131c, r = size / 2;
  for (let py = -1; py <= size; py++) for (let px = -1; px <= size; px++) {
    const x = (px + .5 - r) / r, y = -(py + .5 - r) / r, d = Math.hypot(x, y);
    if (d > 1) {
      if (d < 1 + 1.6 / r) pixels.push([px + 1, py + 1, rim]);
      continue;
    }
    const z = Math.sqrt(1 - d * d), angle = Math.acos(z);
    let ink = null;
    for (const [at, color] of EYE_STOPS) if (angle >= at) ink = color;
    pixels.push([px + 1, py + 1, eyeGlint(x, y, z) ? 0xffffff : angle < EYE_STOPS.at(-1)[0] ? ink : eyeGold(x, y, z)]);
  }
  return pixels;
}

// A guest's gold eye is a small inline avatar. Its dark edge reads over sky.
export const eyeInks = { k: 0x251428, b: 0x934007, g: 0xffa60a, y: 0xffdf45, h: 0xfff3a0,
  w: 0xffffff, t: 0x31f1e2, a: 0x00849e, p: 0x0a0920 };
export const eyeRows = [
  '...wkkkkk....',
  '..kwyhhyykk..',
  '.kwwwyyyyygk.',
  'kwywykkkyygbk',
  'khykttttkyggk',
  'kyktwpppatgbk',
  'kgktppppakgbk',
  'kbkaappptkbbk',
  'kgbkaattkbggk',
  '.kygbkkkbgyk.',
  '..kggyyyygk..',
  '...kkbbbkk...',
  '.....kkk.....',
];
