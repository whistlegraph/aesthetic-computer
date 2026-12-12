import { mix } from "../../lib/sky-paper.mjs";
import { pixelControlColors } from "../../lib/ui/pixel-controls.mjs";

export function sackPalette(tema) {
  return {
    ...pixelControlColors,
    bg: mix(tema.stripeA, [30, 19, 25], 0.52),
    rule: mix(tema.stripeB, [255, 219, 170], 0.42),
  };
}
