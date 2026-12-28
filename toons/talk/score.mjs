// Frame numbers are shared by the actors, camera, effects and the print.
export const fps = 24, frames = 960;
export const dialogue = [
  ["universe", 40, 0.22], ["fly", 134, -0.18], ["fetch", 170, 0.22],
  ["whoa", 296, 0], ["nose", 503, 0.26], ["found", 563, -0.18],
  ["wait", 587, 0.11], ["pencil", 696, 0.19], ["sticks", 763, -0.16], ["point", 821, 0.11],
];
export const openAt = 249, inside = 272, closeAt = 439, outside = 461;
export const clamp = u => Math.min(1, Math.max(0, u));
export const unit = (f, a, b) => clamp((f - a) / (b - a));
export const ease = (f, a, b) => { const u = unit(f, a, b); return u * u * (3 - 2 * u); };
export const arc = u => 4 * u * (1 - u);
export const mix = (a, b, t) => a + (b - a) * t;
