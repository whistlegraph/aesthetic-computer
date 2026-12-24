// What Math Tramp takes from rax: the worked equations, the line that explains
// each one, the notes a run is sung on, and how long the cloth carries a rider.
import { bounceMath } from '../../../rax/trampoline-combo.mjs';
import { callLine, callMelody, countKey, lessonKey } from '../../../rax/trick-calls.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';

const HZ = 60; // rax/world.mjs, which needs the whole room to import
const MOST = 150;
const ROOMS = [17, 24, 35, 60]; // widths to fit: each turns up other equations

// The streak decides the tier; a tier keeps everything easier in play too.
const TIERS = [
  { styles: ['sum', 'minus'], most: 20 },
  { styles: ['sum', 'minus', 'times', 'place'], most: 60 },
  { styles: ['times', 'div', 'frac', 'run', 'square', 'fib'], most: 100 },
  { styles: ['square', 'squares', 'cube', 'root', 'power', 'fact', 'work', 'sigma'], most: MOST },
];

export function baked() {
  const found = new Map();
  for (let n = 2; n <= MOST; n++) for (const room of ROOMS) {
    for (const [style, line] of bounceMath(n, room) || []) found.set(line, { n, style, line });
  }
  // rax works each count out once, so it has few small sums. A first run needs plenty.
  for (let a = 1; a <= 10; a++) for (let b = 1; b <= 10; b++) {
    if (a + b > 2) found.set(`${a}+${b}`, { n: a + b, style: 'sum', line: `${a}+${b}` });
    if (a > b) found.set(`${a}−${b}`, { n: a - b, style: 'minus', line: `${a}−${b}` });
  }
  const tiers = TIERS.map(({ styles, most }) =>
    [...found.values()].filter(q => styles.includes(q.style) && q.n <= most));
  const questions = [...new Set(tiers.flat())];
  const lessons = {};
  for (const q of questions) {
    const key = lessonKey(q.style, q.line);
    q.why = key.slice(5);
    lessons[q.why] = callLine(key).text;
  }
  return {
    questions: questions.map(q => ({ line: q.line, n: q.n, why: q.why })),
    tiers: tiers.map(tier => tier.map(q => questions.indexOf(q) + 1)),
    lessons,
    notes: Array.from({ length: 20 }, (_, i) => callMelody(countKey(i + 1)).at(-1)),
    press: BOWL_TRAMPOLINE.release / HZ,
  };
}
