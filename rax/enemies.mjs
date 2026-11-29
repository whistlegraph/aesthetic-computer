// 👹 Enemies as records (papers/arxiv-rax-enemies: "An Enemy Is a Record").
// An enemy is not code. It is a name, a body written in the object dialect of
// KidLisp (the one the guns are written in: armory.mjs), and a few numbers
// that choose among laws the room already knows how to step (match.mjs
// stepHeads): how it moves, how fast, how big it is, how many rounds end it.
// The room reads only the numbers and the law's name; the page reads the body.
//
//   tier    fodder (one round), tough, elite, boss (stages, a bar in segments)
//   move    seek   straight at the nearest body, as the red head always has
//           drift  slowly, over the body's head, and down on it
//           orbit  round the body at a distance, and now and then in at it
//   stages  a boss is several enemies one after another: when one's rounds
//           are spent the next stands in its place, smaller and quicker
//
// Step 1 (2026-11-28): the red head is record zero and is drawn as it always
// was (no body here); one boss, made by hand, closes every third wave. Nothing
// is generated yet.
export const BOSS_EVERY = 3;
export const STAGE_GUARD = 1.5; // seconds a boss cannot be hurt after a stage of it breaks

const MOLAR_WHOLE = `; Brass Molar
(move 0 (* .08 (sin (* time 2))) 0
  (ink 196 150 58)
  (slab -1.1 -.2 -.9 1.1 1.0 .9)
  (ink 226 184 84)
  (slab -1.1 1.0 -.9 -.35 1.35 -.2)
  (slab .35 1.0 -.9 1.1 1.35 -.2)
  (slab -1.1 1.0 .2 -.35 1.35 .9)
  (slab .35 1.0 .2 1.1 1.35 .9)
  (ink 150 108 40)
  (slab -.95 -1.5 -.7 -.3 -.2 .7)
  (slab .3 -1.5 -.7 .95 -.2 .7)
  (ink 30 22 14)
  (slab -.7 .25 .9 -.3 .6 .96)
  (slab .3 .25 .9 .7 .6 .96)
  (ink 240 70 50)
  (orb -.5 .42 .98 .1 6)
  (orb .5 .42 .98 .1 6)
  (ink 30 22 14)
  (slab -.6 -.1 .9 .6 .08 .96))`;
const MOLAR_CRACKED = `; Brass Molar cracked
(move 0 (* .1 (sin (* time 5))) 0
  (ink 176 132 50)
  (slab -.9 -.2 -.75 .9 .85 .75)
  (ink 214 170 74)
  (slab -.9 .85 -.75 -.3 1.15 -.15)
  (slab .3 .85 .15 .9 1.15 .75)
  (ink 132 94 34)
  (slab -.8 -1.2 -.55 -.25 -.2 .55)
  (ink 20 12 10)
  (slab -.08 -.2 .75 .08 .85 .8)
  (slab .3 .3 .75 .85 .42 .8)
  (ink 255 96 40)
  (orb .45 -.55 .1 .34 8)
  (ink 240 70 50)
  (orb -.42 .4 .8 .11 6)
  (orb .42 .4 .8 .11 6))`;
const MOLAR_CORE = `; Brass Molar core
(move 0 (* .06 (sin (* time 11))) 0
  (ink 255 96 40)
  (orb 0 0 0 .62 10)
  (ink 255 214 120)
  (orb 0 0 0 .34 8)
  (ink 196 150 58)
  (slab -.72 .3 -.2 -.5 .7 .2)
  (slab .5 -.7 -.2 .72 -.3 .2)
  (ink 30 22 14)
  (orb -.22 .16 .56 .09 6)
  (orb .22 .16 .56 .09 6))`;

export const ENEMIES = {
  // Record zero: what the tower has always thrown. One round, and it is drawn by the page's own head (no body).
  head: { id: 'head', tier: 'fodder', name: 'red head', hp: 1, r: 0.42, move: 'seek', body: null },
  'brass-molar': {
    id: 'brass-molar', tier: 'boss', name: 'Brass Molar', symbol: 'tooth',
    stages: [
      { name: 'whole', hp: 12, r: 1.5, move: 'drift', speed: 2.4, body: MOLAR_WHOLE },
      { name: 'cracked', hp: 8, r: 1.2, move: 'orbit', speed: 5, body: MOLAR_CRACKED },
      { name: 'core', hp: 4, r: 0.7, move: 'seek', speed: 6.5, body: MOLAR_CORE },
    ],
  },
};
export const BOSSES = ['brass-molar'];
// Which boss closes a wave, or null: every BOSS_EVERY-th wave has one, in turn.
export const bossFor = (wave) => (wave > 0 && wave % BOSS_EVERY === 0 ? BOSSES[(wave / BOSS_EVERY - 1) % BOSSES.length] : null);
