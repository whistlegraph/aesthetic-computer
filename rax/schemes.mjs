// 🎮 Schemes (2026-11-29: the word for a thing to play in rax, the written form of it: its goals, its enemies and its rules. They were "gametypes". One playing of a scheme is a run, or a match when sides contest it; papers/arxiv-rax-naming-play): a room whose name a scheme claims plays by that scheme's rules
// and wears its interface. Each is one object: `at(room)`, `flat` (bodies
// keep to the z = 0 plane), `ledges` (its fixed boxes), `camera(me, players,
// aspect)`, `legend` ({ keys, pad, touch } rows, as view.mjs's LEGEND) and
// `hud` (false for the parts of rax's own interface it does without:
// reticle, face, aim). Add a scheme here and the client and view follow.
import { SCHEME as botbop } from './bop.mjs';

export const SCHEMES = [botbop];
export const schemeFor = (room) => SCHEMES.find((g) => g.at(room)) || null;
