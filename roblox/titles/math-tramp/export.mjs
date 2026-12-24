// What Math Tramp takes from rax: the questions, and how long the cloth
// carries a rider down before it lets go.
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { bounceEquations } from '../../../rax/trampoline-combo.mjs';
import { mathBank } from '../kit/math-bank.mjs';

const HZ = 60; // rax/world.mjs, which needs the whole room to import
// What stands either side of a counted bounce, as in the bowl.
const COUNTED = 200;
const counts = () => Array.from({ length: COUNTED }, (_, i) => bounceEquations(i + 1) || []);
export const baked = () => ({ ...mathBank(), counts: counts(), press: BOWL_TRAMPOLINE.release / HZ });
