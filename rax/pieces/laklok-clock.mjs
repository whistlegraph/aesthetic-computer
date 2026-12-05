// 🕰️ A clock face on the laklok clock tower (laklok.mjs): Copenhagen's time,
// with hands. It hears nothing. The host gives `clock.now()` (milliseconds).
import { laklokTime } from '../laklok.mjs';

const FACE = '#f3ecd8', RIM = '#2a2118', MARK = '#2a2118', HAND = '#1b1510', SECOND = '#c0392b';

// A hand: a line from the middle, `turn` of the way round from twelve, thickened by drawing it beside itself.
function hand({ ink, line }, cx, cy, turn, long, thick, color, tail = 0) {
  const a = turn * 2 * Math.PI, dx = Math.sin(a), dy = -Math.cos(a);
  ink(color);
  for (let k = -thick; k <= thick; k++) {
    const ox = -dy * k * 0.5, oy = dx * k * 0.5;
    line(cx - dx * tail + ox, cy - dy * tail + oy, cx + dx * long + ox, cy + dy * long + oy);
  }
}

let drawn = new WeakMap(); // each face's last second, so a face is drawn once a second
function paint(api) {
  const { wipe, ink, box, plot, screen, clock } = api, t = laklokTime(clock.now());
  if (drawn.get(screen) === t.s) return;
  drawn.set(screen, t.s);
  const { width: w, height: h } = screen, cx = (w - 1) / 2, cy = (h - 1) / 2, r = Math.min(w, h) / 2 - 1;
  wipe(RIM);
  // The dial: every pixel within the rim.
  ink(FACE);
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) if (Math.hypot(x - cx, y - cy) <= r - 2) plot(x, y);
  // Twelve marks, the quarters heavier.
  for (let k = 0; k < 12; k++) {
    const a = (k / 12) * 2 * Math.PI, quarter = k % 3 === 0, size = Math.max(1, Math.round(r / (quarter ? 9 : 16)));
    const mx = cx + Math.sin(a) * (r - 4 - size), my = cy - Math.cos(a) * (r - 4 - size);
    ink(MARK).box(Math.round(mx - size / 2), Math.round(my - size / 2), size + 1, size + 1);
  }
  hand(api, cx, cy, t.hour, r * 0.5, Math.max(1, Math.round(r / 14)), HAND, r * 0.08);
  hand(api, cx, cy, t.minute, r * 0.78, Math.max(1, Math.round(r / 22)), HAND, r * 0.1);
  hand(api, cx, cy, t.second, r * 0.82, 0, SECOND, r * 0.16);
  ink(HAND).box(Math.round(cx - 1), Math.round(cy - 1), 3, 3);
}

export { paint };
