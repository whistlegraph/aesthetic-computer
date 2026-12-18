// Rainbow, recovered from the Construct "Rainbow" sheet. It is not a brush at
// all — it draws nothing and adds nothing. It applies the AdjustHSL effect to
// the whole painting and walks its hue parameter, so it belongs with the pixel
// transforms rather than with the shapes.
//
// The sheet, in full: a repeating 0.1s "ShiftHue" timer does `hueShift += 1`
// and sets AdjustHSL parameter 0 to `abs(hueShift)`; when `hueShift` reaches
// 100 it is set to -100. The applied rotation is therefore a triangle wave
// 100 → 0 → 100 over twenty seconds, and `rainbow - theme` loops at -5 dB
// underneath it.
//
// The seed sets the starting phase. np-motion advances the wave.

const frozen = (value) => Object.freeze(value);

export const RAINBOW = frozen({
  shiftSeconds: .1,       // Timer "ShiftHue"
  step: 1,                // hueShift += 1
  bounds: frozen([-100, 100]),
  cue: "rainbow - theme",
  cueVolume: -5,
  cueTag: "HueShift",
  effect: "AdjustHSL",
});

// Construct's AdjustHSL takes its hue parameter as a percentage of a full
// rotation, so 100 is all the way round.
const TURN = 360 / 100;

// Rotation keeps channel min and max. Only the middle component changes.
// Reuse the output array for every pixel to avoid heap traffic at 10 Hz.
function rotateHue(output, i, turns) {
  const r = output[i], g = output[i + 1], b = output[i + 2];
  const hi = Math.max(r, g, b), lo = Math.min(r, g, b), delta = hi - lo;
  if (!delta) return;
  const hue = hi === r ? (g - b) / delta : hi === g ? 2 + (b - r) / delta : 4 + (r - g) / delta;
  const sector = (hue + turns + 6) % 6;
  const mid = lo + Math.round(delta * (1 - Math.abs(sector % 2 - 1)));
  output[i] = sector < 1 || sector >= 5 ? hi : sector < 2 || sector >= 4 ? mid : lo;
  output[i + 1] = sector < 1 ? mid : sector < 3 ? hi : sector < 4 ? mid : lo;
  output[i + 2] = sector < 2 ? lo : sector < 3 ? mid : sector < 5 ? hi : mid;
}

export const rainbowProposal = frozen({
  version: 1,
  slug: "rainbow",
  label: "Rainbow",
  compatible: true,
  kind: "pixel-transform",
  fidelity: "event-sheet-exact",
  source: frozen({ ...RAINBOW, file: "/nopaint.art/data.json", sheet: "Rainbow",
    cycle: "hueShift += 1 every .1s; at 100 it becomes -100; AdjustHSL hue = abs(hueShift)",
    cycleSeconds: 20,
    animation: "20 s cycle sampled every 100 ms" }),
  generate({ random, base }) {
    // Any point on the recovered wave is a legal rotation, so take one.
    const shift = Math.round(random() * RAINBOW.bounds[1]);
    return frozen({ ...base, kind: "rainbow", transform: "rainbow", shift,
      brush: frozen({ slug: "rainbow", params: frozen([String(shift)]),
        colon: frozen([]),
        parameters: frozen({ shift, degrees: shift * TURN, effect: RAINBOW.effect }) }) });
  },
  applyPixels(pixels, width, height, { shift }) {
    const output = new Uint8ClampedArray(pixels);
    const turns = (shift * TURN / 60 % 6 + 6) % 6;
    if (turns) for (let i = 0; i < output.length; i += 4) {
      if (output[i + 3]) rotateHue(output, i, turns);
    }
    return output;
  },
});
