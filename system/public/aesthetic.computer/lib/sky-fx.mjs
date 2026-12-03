// 🌧️ Sky fx: the sky paper (lib/sky-paper.mjs) laid as a gradient, with
// what the weather over 90026 is doing drawn on it: drifting cloud, rain,
// snow and, on a dark clear night, stars. Nothing is kept between frames but
// the gradient: every mote's place is a function of its number and the time,
// so the effects cost no state and any two frames agree.

import { mix } from "./sky-paper.mjs";

const hash = (i, s) => { const v = Math.sin(i * 12.9898 + s * 78.233) * 43758.5453; return v - Math.floor(v); };
const wrap = (v, n) => ((v % n) + n) % n;
let gradient = null; // { key, bitmap }

// Paint the paper and its weather over the whole screen. Returns how soon
// the next frame is wanted: 0 for every frame, a number of ms, or null.
export function paintSky($, paper, t = performance.now() / 1000) {
  const { width: w, height: h } = $.screen;
  const key = `${w}x${h}|${paper.top}|${paper.bottom}`;
  if (gradient?.key !== key) {
    const bitmap = $.painting(w, h, (p) => {
      for (let y = 0; y < h; y++) p.ink(...mix(paper.top, paper.bottom, h > 1 ? y / (h - 1) : 0)).line(0, y, w - 1, y);
    });
    gradient = bitmap?.pixels ? { key, bitmap } : null;
  }
  if (gradient) $.paste(gradient.bitmap, 0, 0, 1, true);
  else $.wipe(...paper.background);

  const wx = paper.weather;
  const area = w * h;
  // The wind blows from `from` (degrees): from the west it carries things east.
  const drift = -Math.sin((wx.from * Math.PI) / 180) * Math.min(1, wx.wind / 8);

  if (wx.stars > 0) {
    const count = Math.min(140, Math.round(area / 900));
    for (let i = 0; i < count; i++) {
      const x = Math.floor(hash(i, 1) * w), y = Math.floor(hash(i, 2) * h * 0.7);
      const bright = hash(i, 3) > 0.85;
      $.ink(...wx.flake, Math.round(wx.stars * (bright ? 200 : 90 + hash(i, 4) * 60)));
      bright ? $.box(x, y, 2, 2) : $.plot(x, y);
    }
  }

  if (wx.cloud > 0.15) {
    const count = 2 + Math.round(wx.cloud * 5), span = w + 200;
    const alpha = Math.round(14 + wx.cloud * 26);
    for (let i = 0; i < count; i++) {
      const speed = (2 + hash(i, 6) * 3) * (drift || 0.4) * 2;
      const cx = wrap(hash(i, 4) * span + t * speed, span) - 100;
      const cy = h * 0.08 + hash(i, 5) * h * 0.7;
      const r = 16 + hash(i, 7) * Math.min(56, h / 6);
      $.ink(...wx.cloudInk, alpha);
      for (let k = 0; k < 4; k++) {
        $.circle(Math.round(cx + (k - 1.5) * r * 0.8), Math.round(cy + Math.sin(k * 2.1 + i) * r * 0.25), Math.round(r * (0.6 + hash(i * 4 + k, 8) * 0.5)), true);
      }
    }
  }

  if (wx.rain > 0) {
    const count = Math.min(260, Math.round(wx.rain * area / 380));
    const slant = drift * 0.5;
    $.ink(...wx.drop, Math.round(70 + wx.rain * 70));
    for (let i = 0; i < count; i++) {
      const len = 4 + hash(i, 9) * 6, v = 150 + hash(i, 10) * 130;
      const y = wrap(hash(i, 11) * h + t * v, h + len) - len;
      const x = wrap(hash(i, 12) * w + y * slant, w);
      $.line(Math.round(x), Math.round(y), Math.round(x + slant * len), Math.round(y + len));
    }
  }

  if (wx.snow > 0) {
    const count = Math.min(220, Math.round(wx.snow * area / 500));
    $.ink(...wx.flake, 210);
    for (let i = 0; i < count; i++) {
      const v = 16 + hash(i, 13) * 24;
      const y = wrap(hash(i, 14) * h + t * v, h);
      const x = wrap(hash(i, 15) * w + Math.sin(t * 0.9 + i) * 5 + t * drift * 12, w);
      hash(i, 16) > 0.7 ? $.box(Math.round(x), Math.round(y), 2, 2) : $.plot(Math.round(x), Math.round(y));
    }
  }

  if (wx.rain > 0 || wx.snow > 0) return 0;
  if (wx.cloud > 0.15) return 120; // Cloud drifts slowly: a few frames a second.
  return null;
}
