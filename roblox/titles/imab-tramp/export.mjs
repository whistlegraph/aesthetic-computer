// What the butterfly obby takes from rax: the drawing, the syllables, the tune,
// where the stones stand and what colour they are.
import { readFileSync } from 'node:fs';
import { MELODY, STONES } from '../../../rax/obby.mjs';
import { butterfly, IMAB, strokeDuration } from '../../../rax/stone-glyphs.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';

const HZ = 60; // rax/world.mjs
const round = n => Math.round(n * 1e4) / 1e4;

// rax keeps its inks and which strokes are wings inside obby-stones.mjs, so they
// are read out of its source. If the line moves, the bake stops here.
const source = readFileSync(new URL('../../../rax/obby-stones.mjs', import.meta.url), 'utf8');
const find = pattern => source.match(pattern)?.slice(1) ?? (() => { throw new Error(`obby-stones.mjs no longer has ${pattern}`); })();
const ink = name => find(new RegExp(`\\b${name}=0x([0-9a-f]{6})`))[0];
const gold = find(/const gold = 0x([0-9a-f]{6})/)[0];
const [line, warm, cool] = find(/stone\.heat>(\.\d+) \? 0x([0-9a-f]{6}) : 0x([0-9a-f]{6})/);
const wing = side => find(new RegExp(`\\b${side}=((?:i===\\d+(?: \\|\\| )?)+)`))[0].match(/\d+/g).map(Number);
const left = wing('left'), right = wing('right');

export const baked = () => ({
  strokes: butterfly.map(([text], i) => ({
    text, seconds: round(strokeDuration(i + 1)), points: IMAB[i].map(p => p.map(round)),
    side: left.includes(i) ? -1 : right.includes(i) ? 1 : 0,
  })),
  notes: [...MELODY],
  stones: STONES.map(s => ({ angle: round(s.angle), track: round(s.track), y: round(s.y), heat: round(s.heat),
    ink: s.summit ? gold : s.heat > Number(line) ? warm : cool })),
  inks: { mint: ink('mint'), rose: ink('rose'), paper: ink('paper'), gold },
  // The engine asks for these: no sums here, so nothing to explain or to count.
  lessons: {}, counts: [], press: BOWL_TRAMPOLINE.release / HZ,
});
