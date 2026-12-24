// What Math Tramp takes from rax: the questions, and how long the cloth
// carries a rider down before it lets go.
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { mathBank } from '../kit/math-bank.mjs';

const HZ = 60; // rax/world.mjs, which needs the whole room to import
export const baked = () => ({ ...mathBank(), press: BOWL_TRAMPOLINE.release / HZ });
