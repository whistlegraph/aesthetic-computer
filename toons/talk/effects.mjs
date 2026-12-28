import { cues } from "../../system/public/aesthetic.computer/disks/toons.mjs";
import { mix } from "./score.mjs";

// Recut the foley by action, so the original contacts stay attached to the feet.
export function effects() {
  const score = [];
  function reuse(first, last, frame, gain = 1, stretch = 1) {
    for (const { f, kind, params } of cues) {
      if (f < first || f > last) continue;
      score.push({ f: frame + Math.round((f - first) * stretch), kind,
        params: { ...params, volume: params.volume * gain } });
    }
  }
  function slide(f, tone, end, duration, volume, pan = 0, type = "sine") {
    score.push({ f, kind: "synth", params: { type, tone, slide: end,
      duration, volume, pan, attack: 0.14, decay: 0.76 } });
  }
  function gust(f, duration, volume, cutoff, pan, direction = "out") {
    score.push({ f, kind: "breath", params: { duration, volume, cutoff, pan, direction, pressure: 0.97 } });
  }
  function swoop(frame, pan, gain = 1) {
    gust(frame, 0.46, gain * 0.86, 1750, -pan, "in");
    gust(frame + 7, 0.83, gain * 0.88, 940, pan);
    slide(frame + 3, 161, 54, 0.79, gain * 0.19, pan, "triangle");
    slide(frame + 4, 1468, 236, 0.49, gain * 0.075, pan);
  }
  reuse(0, 35, 0, 0.86);
  reuse(36, 43, 36, 0.44);
  reuse(52, 80, 62, 0.68, 1.16);
  reuse(80, 80, 128, 0.75);
  reuse(87, 98, 208, 0.81);
  reuse(99, 104, 220, 0.90);
  reuse(105, 123, 225);
  reuse(124, 150, 237);
  swoop(249, 0.8, 1.36);
  slide(250, 84, 826, 1.22, 0.28);
  slide(254, 1573, 223, 0.81, 0.19);
  // A wind bed and individual streaks passing on alternating sides.
  for (const side of [-1, 1]) {
    gust(256, 8.2, 0.37, 526, 0.72 * side);
    gust(329, 5.2, 0.26, 1090, 0.75 * side, "in");
  }
  for (const [i, f] of [270, 284, 315, 347, 369, 388, 408, 426, 441].entries()) {
    const pan = i % 2 ? 0.75 : -0.75;
    swoop(f, pan, f >= 292 && f <= 365 ? 0.48 : 0.93);
    reuse(80, 80, f + 7, 0.9);
  }
  for (let i = 0; i < 17; i++) {
    const n = 1970 + 906 * Math.sin(i * 73);
    const t = i / 17;
    slide(263 + i * 11, n, n * 1.36, 0.076, 0.038, mix(-1, 1, t));
  }
  slide(428, 170, 1525, 0.84, 0.17);
  reuse(146, 216, 444);
  reuse(218, 224, 556, 0.6);
  reuse(243, 253, 595, 0.82);
  reuse(254, 350, 606);
  reuse(351, 353, 757, 0.66);
  gust(759, 0.37, 0.4, 1840, 0.28);
  reuse(80, 80, 815, 0.77);
  reuse(80, 80, 844, 0.63);
  reuse(52, 79, 882, 0.88, 0.83);
  reuse(80, 80, 906);
  reuse(351, 367, 914, 0.78);
  reuse(378, 407, 931, 0.84);
  return score.sort((a, b) => a.f - b.f);
}
