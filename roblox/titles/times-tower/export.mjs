// Times Tower runs on Math Trampoline's engine: the same cloth, counts and lessons.
import { baked as tramp } from '../math-tramp/export.mjs';

export const baked = () => {
  const { lessons, notes, counts, press } = tramp();
  return { lessons, notes, counts, press };
};
