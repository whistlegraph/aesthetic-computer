// All three hosts use this 60 Hz proposal clock. Sample a transform from
// the accepted paper at the requested tick. Neither display refresh rate nor
// the number of previews already seen should affect which pixels Paint keeps.
import { nudgedPixels } from "./np-nudge.mjs";

// Period of each Construct timer in milliseconds. Spin interpolates the
// original 1, 2 or 3 degrees per tenth second at each display tick.
const period = Object.freeze({
  mirror: 50, scroll: 100, zoom: 95, recurse: 100, turn: 1250,
  flip: 1000, invert: 500, rainbow: 100, saturate: 25, contrast: 50,
  "light-bump": 100, blur: 75, sharpen: 72, quicksand: 40, breathe: 40,
});

// Step numbers can skip ahead, repeat, or move backwards when a player
// grabs an earlier picture. No accumulating timeouts or per-frame RNG.
function stepAt(name, tick) {
  if (name === "spin") return Math.floor(tick);
  if (name === "noise") return Math.floor(tick / 2);
  const ms = period[name];
  return ms ? Math.floor(tick * 1000 / (60 * ms)) : 0;
}
const wrap = (n, m) => (n % m + m) % m;
const sweep = (n, high) => high - Math.abs(wrap(n, 2 * high) - high);
const between = (n, lo, hi) => lo + sweep(n - lo, hi - lo);
const clamp = (n, lo, hi) => Math.min(hi, Math.max(lo, n));

function parametersAt(name, p, step, width, height, original) {
  if (!step) return p;
  switch (name) {
    case "spin": return { ...p, angle: (p.angle + step * (p.speed ?? 1) / 6) % 360 };
    case "scroll": {
      const size = p.horizontal ? width : height;
      return { ...p, offset: wrap(p.offset + step * (p.gap ?? 1), size) };
    }
    case "mirror": {
      if (width < 3) return p;
      const limit = width - 2;
      const phase = wrap(original.axis - (original.direction > 0 ? 1 : 0) + original.direction * step, 2 * limit);
      // Keep the receiving half on the same side until the sweep turns.
      const direction = (phase < limit ? 1 : -1) * original.direction;
      const lo = direction > 0 ? 1 : 0;
      const axis = sweep(phase, limit) + lo + p.axis - original.axis;
      return { ...p, axis: clamp(axis, lo, width - 2 + lo), direction };
    }
    case "turn": return { ...p, quarterTurns: (p.quarterTurns + step) % 4 };
    case "flip": case "invert": return { ...p, bypass: Boolean(step % 2) };
    case "zoom": {
      const phase = Math.log1p(p.level / 8) / Math.log(1.1);
      const scale = 1.1 ** sweep(phase + step, 17);
      return { ...p, scale: p.zoomIn ? scale : 1 / scale };
    }
    case "recurse": {
      const amount = 1 - (1 - 1 / p.division) ** (1 + sweep(step, p.division * 2));
      return { ...p, scale: p.zoomOut ? 1 - amount : 1 + amount };
    }
    case "breathe": {
      const low = Math.min(.85, 4 / p.radius);
      const phase = Math.asin(clamp((p.magnitude - low) / (1 - low), 0, 1));
      const magnitude = low + (1 - low) * Math.abs(Math.sin(phase + step * Math.PI / 150));
      return { ...p, magnitude };
    }
    case "quicksand": return { ...p, amount: between(p.amount + step * .2, -4, 4) };
    case "rainbow": {
      const shift = sweep(p.shift + step, 100);
      return { ...p, shift, degrees: shift * 3.6 };
    }
    case "saturate": return { ...p, shift: between(p.shift + step * .02, -1, .9) };
    case "contrast": return { ...p, shift: between(p.shift + step * .01, -.5, .5) };
    case "light-bump": return { ...p, shift: Math.round(between(p.shift + step * 2, -76, 76)) };
    case "noise": return { ...p, seed: (p.seed + Math.imul(step, 0x9e3779b9)) >>> 0,
      strength: between(p.strength + step, 10, 100) };
    case "blur": return { ...p, radius: 1 + Math.floor(sweep(step, 20) / 4) };
    case "sharpen": return { ...p, amount: sweep(p.amount + step * .05, 1.5) };
    default: return p;
  }
}

// This cache belongs to one proposal. The key includes the score because
// a nudge may change the centre or rotation without advancing the clock.
export function pixelPreview(contract, initial, painting, source) {
  if (!contract.applyPixels) return null;
  const { width, height } = painting;
  const pixels = source ?? new Uint8ClampedArray(painting.pixels);
  const name = contract.slug, original = initial.brush.parameters;
  let previous, previousStep, result, parameters;
  return {
    get parameters() { return parameters; },
    sample(score, tick = 0) {
      const step = stepAt(name, tick);
      if (step === previousStep && score === previous) return result;
      const p = parametersAt(name, score.brush.parameters, step, width, height, original);
      // A blur may hold the same integer radius over several timer steps.
      if (name === "blur" && score === previous && p.radius === parameters.radius) return result;
      parameters = p;
      previousStep = step;
      previous = score;
      const full = p.bypass ? pixels : contract.applyPixels(pixels, width, height, p);
      result = score.nudge?.mode === "focus" ? nudgedPixels(contract, score, { width, height, pixels }, full) : full;
      return result;
    },
  };
}
