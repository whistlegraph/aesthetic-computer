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
// The red head closes its jaw at phase π. The audible attack uses the same clock as the mesh.
export const jawPhase = (time, number) => (time + number * 0.37) * 9;
export const munchEnvelope = phase => Math.exp(-5 * ((phase + Math.PI) % (2 * Math.PI)));

const KITE_RATE = 4.2, BELL_RATE = 2.8;
export const kiteStroke = time => Math.sin(time * KITE_RATE);
export const bellStrike = time => ((1 + Math.sin(time * BELL_RATE)) / 2) ** 8;

export const BOSS_EVERY = 3;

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
  (orb 0 0 0 .62 8)
  (ink 255 214 120)
  (orb 0 0 0 .34 8)
  (ink 196 150 58)
  (slab -.72 .3 -.2 -.5 .7 .2)
  (slab .5 -.7 -.2 .72 -.3 .2)
  (ink 30 22 14)
  (orb -.22 .16 .56 .09 6)
  (orb .22 .16 .56 .09 6))`;

// 🪜 The ladder's hand-made rungs (step 2 of the paper, 2026-11-28). Nothing here is generated.
// 😠 A sprite of its own (2026-11-29, @jeffrey: "custom enemy sprites in cursor too"): an enemy's record, or a stage of a boss, may carry `face`, a KidLisp body that is only ever seen flat, in the crosshair that is on it (view.mjs, by profile.mjs). One with no `face` is shown by its own body. The red head has no body of its own (the page's head is drawn for it), so its face is written here.
const HEAD_FACE = `; Red Head
(move 0 (* .03 (sin (* time 9))) 0
  (ink 200 40 40)
  (orb 0 0 0 .42 8)
  (ink 120 16 20)
  (slab -.3 -.26 .3 .3 -.14 .44)
  (ink 255 236 200)
  (slab -.24 -.24 .4 -.14 -.16 .46)
  (slab -.05 -.24 .4 .05 -.16 .46)
  (slab .14 -.24 .4 .24 -.16 .46)
  (ink 255 230 90)
  (orb -.16 .1 .36 .09 6)
  (orb .16 .1 .36 .09 6)
  (ink black)
  (orb -.15 .08 .43 .04 6)
  (orb .15 .08 .43 .04 6)
  (slab -.3 .2 .36 -.06 .26 .44)
  (slab .06 .2 .36 .3 .26 .44))`;
const GNAT = `; Gnat
(move 0 (* .05 (sin (* time 18))) 0
  (ink 214 220 90)
  (orb 0 0 0 .2 8)
  (ink 240 250 255)
  (slab -.44 .04 -.1 -.12 .08 .12)
  (slab .12 .04 -.1 .44 .08 .12)
  (ink 40 44 30)
  (orb -.08 .05 .17 .05 6)
  (orb .08 .05 .17 .05 6)
  (ink 200 60 40)
  (slab -.02 -.1 .16 .02 -.04 .3))`;
const ANVIL = `; Anvil Jaw
(move 0 (* .05 (sin (* time 3))) 0
  (ink 70 76 92)
  (slab -.55 -.1 -.45 .55 .5 .45)
  (ink 96 104 124)
  (slab -.6 .5 -.5 .6 .62 .5)
  (ink 50 54 66)
  (slab -.5 -.55 -.35 .5 -.2 .5)
  (ink 255 96 40)
  (orb -.25 .22 .46 .1 6)
  (orb .25 .22 .46 .1 6)
  (ink 230 230 220)
  (slab -.4 -.2 .44 -.25 -.08 .5)
  (slab -.1 -.2 .44 .1 -.08 .5)
  (slab .25 -.2 .44 .4 -.08 .5))`;
const KITE = `; Ribbon Kite
(ink 40 49 101)
(slab -.08 .28 -.35 .08 .42 .28)
(ink 240 68 152)
(move 0 .30 0
  (rotate z (+ .24 (* .7 (sin (* time ${KITE_RATE}))))
    (slab .04 -.01 -.14 .67 .14 .16)
    (slab .19 -.04 -.35 .44 .14 -.13))
  (rotate z (- -.24 (* .7 (sin (* time ${KITE_RATE}))))
    (slab -.67 -.01 -.14 -.04 .14 .16)
    (slab -.44 -.04 -.35 -.19 .14 -.13)))
(ink 255 222 94)
(move 0 .31 0 (rotate z .785 (slab -.16 -.16 .16 .16 .16 .34)))
(ink 40 49 101)
(slab -.075 .30 .33 .075 .35 .36)`;
const KITE_FACE = `; Ribbon Kite face
(move 0 .48 0
  (rotate z .785
    (ink 240 68 152)
    (slab -.31 -.31 0 .31 .31 .05)
    (ink 255 222 94)
    (slab -.16 -.16 .05 .16 .16 .08))
  (ink 40 49 101)
  (move 0 (* .025 (sin (* time ${KITE_RATE}))) 0
    (slab -.13 -.065 .08 .13 .065 .11)))`;
const BELL = `; Toll Bell
(ink 111 71 47)
(slab -.23 .64 -.23 .23 .81 .23)
(ink 226 153 56)
(slab -.36 .40 -.30 .36 .65 .30)
(ink 255 195 72)
(slab -.5 .32 -.36 .5 .42 .36)
(ink 47 35 63)
(slab -.48 .1 -.29 -.40 .34 .29)
(slab .40 .1 -.29 .48 .34 .29)
(move (* .28 (sin (* time ${BELL_RATE}))) 0 0
  (ink 90 226 218)
  (orb 0 .15 .16 .12 6))`;
const BISHOP = `; Glass Bishop
(move 0 (* .1 (sin (* time 2))) 0
  (ink 120 200 230)
  (slab -.35 -.8 -.35 .35 .2 .35)
  (ink 170 230 250)
  (slab -.25 .2 -.25 .25 .6 .25)
  (ink 220 245 255)
  (orb 0 .78 0 .2 8)
  (ink 255 80 160)
  (slab -.36 -.1 .3 .36 0 .37)
  (ink 20 30 50)
  (orb -.12 .36 .26 .06 6)
  (orb .12 .36 .26 .06 6))`;

// 🌴 The jungle's own (jungle.mjs, 2026-12-19): what comes at a body in the clearing behind the door in the pool. Records as the tower's are, stepped by the same laws; they close no wave of the tower's (not among BOSSES), only a mission's (missionWave, missionBoss).
const MOSQUITO = `; Mosquito
(move 0 (* .05 (sin (* time 21))) 0
  (ink 58 46 40)
  (slab -.13 -.14 -.26 .13 .14 .16)
  (ink 150 44 40)
  (orb 0 0 -.26 .19 6)
  (ink 206 232 226)
  (rotate z (* .4 (sin (* time 34))) (slab .1 .06 -.12 .4 .14 .1))
  (rotate z (* -.4 (sin (* time 34))) (slab -.4 .06 -.12 -.1 .14 .1))
  (ink 40 32 28)
  (slab -.24 -.3 -.04 -.18 -.08 .02)
  (slab .18 -.3 -.04 .24 -.08 .02)
  (ink 232 214 120)
  (slab -.02 -.03 .16 .02 .03 .5)
  (ink 220 60 40)
  (orb -.08 .07 .15 .06 6)
  (orb .08 .07 .15 .06 6))`;
const PARROT = `; Macaw
(ink 214 48 44)
(slab -.17 .06 -.3 .17 .46 .2)
(ink 250 206 60)
(slab -.1 .18 -.5 .1 .26 -.3)
(ink 36 104 214)
(move 0 .34 0
  (rotate z (+ .24 (* .7 (sin (* time ${KITE_RATE}))))
    (slab .1 -.05 -.2 .6 .07 .16))
  (rotate z (- -.24 (* .7 (sin (* time ${KITE_RATE}))))
    (slab -.6 -.05 -.2 -.1 .07 .16)))
(ink 214 48 44)
(orb 0 .44 .26 .17 6)
(ink 244 238 220)
(slab -.12 .42 .3 .12 .52 .4)
(ink 40 34 30)
(slab -.05 .3 .36 .05 .42 .52)
(orb -.09 .49 .39 .035 6)
(orb .09 .49 .39 .035 6)`;
const BEETLE = `; Horn Beetle
(move 0 (* .04 (sin (* time 3))) 0
  (ink 30 96 72)
  (slab -.5 -.1 -.5 .5 .38 .3)
  (ink 52 148 104)
  (slab -.46 .38 -.46 -.03 .48 .26)
  (slab .03 .38 -.46 .46 .48 .26)
  (ink 24 54 46)
  (slab -.34 -.06 .3 .34 .3 .52)
  (ink 20 30 28)
  (slab -.06 .2 .5 .06 .3 .9)
  (slab -.06 .3 .8 .06 .52 .9)
  (slab -.62 -.3 -.3 -.5 -.1 -.2)
  (slab .5 -.3 -.3 .62 -.1 -.2)
  (slab -.62 -.3 .05 -.5 -.1 .15)
  (slab .5 -.3 .05 .62 -.1 .15)
  (ink 255 190 60)
  (orb -.2 .16 .53 .07 6)
  (orb .2 .16 .53 .07 6))`;
// 🫀 The idol is knocked back by every round that lands and is back in a fifth of a second (`hit`: object-language.mjs BODY_STATES). The page draws it; the room's hit boxes stay where it is.
const RECOIL = '(* -.3 (max 0 (- 1 (* 5 hit))))';
const IDOL_WHOLE = `; Moss Idol
(move 0 (* .08 (sin (* time 2))) ${RECOIL}
  (ink 124 122 104)
  (slab -1.1 -1.2 -.9 1.1 1.0 .9)
  (ink 146 144 122)
  (slab -1.25 1.0 -1.0 1.25 1.3 1.0)
  (ink 84 122 58)
  (slab -1.25 1.3 -1.0 -.2 1.42 .4)
  (slab .5 1.3 -.6 1.25 1.4 1.0)
  (slab -1.14 -.2 -.5 -1.1 .9 .5)
  (ink 96 94 80)
  (slab -.2 -.5 .9 .2 .35 1.1)
  (ink 28 26 22)
  (slab -.75 .3 .9 -.3 .62 .96)
  (slab .3 .3 .9 .75 .62 .96)
  (slab -.7 -.95 .9 .7 -.68 .96)
  (ink 110 255 150)
  (orb -.52 .46 .98 .11 6)
  (orb .52 .46 .98 .11 6)
  (ink 222 216 190)
  (slab -.6 -.8 .92 -.42 -.68 .99)
  (slab -.1 -.8 .92 .1 -.68 .99)
  (slab .42 -.8 .92 .6 -.68 .99))`;
const IDOL_CRACKED = `; Moss Idol cracked
(move 0 (* .1 (sin (* time 5))) ${RECOIL}
  (ink 112 110 94)
  (slab -.9 -1.0 -.75 .9 .8 .75)
  (ink 134 132 112)
  (slab -1.0 .8 -.8 -.25 1.05 .8)
  (ink 84 122 58)
  (slab -1.0 1.05 -.8 -.4 1.14 .2)
  (ink 20 18 14)
  (slab -.07 -1.0 .75 .07 .8 .8)
  (slab .2 .1 .75 .85 .2 .8)
  (slab -.6 .28 .75 -.26 .52 .8)
  (ink 110 255 150)
  (orb -.43 .4 .8 .1 6)
  (orb .48 .44 .4 .3 8)
  (ink 222 216 190)
  (slab -.5 -.68 .76 -.34 -.56 .82))`;
const IDOL_HEART = `; Moss Idol heart
(move 0 (* .06 (sin (* time 11))) ${RECOIL}
  (ink 60 220 120)
  (orb 0 0 0 .6 8)
  (ink 210 255 190)
  (orb 0 0 0 .32 8)
  (ink 124 122 104)
  (slab -.72 .28 -.2 -.5 .7 .2)
  (slab .5 -.7 -.2 .72 -.28 .2)
  (ink 84 122 58)
  (slab -.72 .7 -.2 -.5 .78 .2)
  (ink 20 40 26)
  (orb -.22 .16 .54 .09 6)
  (orb .22 .16 .54 .09 6))`;
export const JUNGLE_ENEMIES = {
  mosquito: { id: 'mosquito', tier: 'fodder', name: 'mosquito', hp: 1, r: 0.3, pace: 1.4, move: 'weave', body: MOSQUITO },
  macaw: { id: 'macaw', tier: 'fodder', name: 'Macaw', hp: 1, r: 0.42, pace: 1.05, move: 'swoop', body: PARROT, centerY: 0.36,
    voice: { wave: 'sawtooth', frequency: t => 620 + 180 * kiteStroke(t), gain: t => 0.2 + 0.2 * kiteStroke(t) } },
  beetle: { id: 'beetle', material: 'iron', tier: 'tough', name: 'Horn Beetle', hp: 3, r: 0.6, pace: 0.8, move: 'drift', body: BEETLE },
  'moss-idol': {
    id: 'moss-idol', material: 'iron', tier: 'boss', name: 'Moss Idol', symbol: 'moss-idol',
    stages: [
      { name: 'whole', hp: 12, r: 1.5, move: 'drift', speed: 2.4, body: IDOL_WHOLE },
      { name: 'cracked', hp: 8, r: 1.2, move: 'orbit', speed: 5, body: IDOL_CRACKED },
      { name: 'heart', material: 'core', hp: 4, r: 0.7, move: 'seek', speed: 6.5, body: IDOL_HEART },
    ],
  },
};
// ✏️ The drawn cast (2026-12-20): enemies read out of Jeffrey's drawings, the archive of 3,996 kept at
// drawings-rey-sc.jas.life (papers/jeffrey-platter; each `drawing` below is its id there). Not the picture stood
// up as a card: the character in it built again in the dialect, from its colours, its parts and what it is doing in
// the picture, and given the law that suits it. (@jeffrey: "my illustrations with characters and worlds etc", "i
// think those should be interpreted more".) Records as the jungle's are: among no wave of the tower's, only a
// mission's (DRAWN_MISSION), which waits for a room, the first of the worlds in the drawings.
// Skittlemouth (377, 2009): a grin with nothing round it, yellow lips and round yellow teeth. The lower lip chews.
const SKITTLEMOUTH = `; Skittlemouth
(move 0 (* .05 (sin (* time 7))) 0
  (ink 14 11 6)
  (capsule -.46 .22 0 -.32 .03 0 .19 4)
  (capsule -.32 .03 0 -.16 -.11 0 .19 4)
  (capsule -.16 -.11 0 0 -.15 0 .19 4)
  (capsule 0 -.15 0 .16 -.11 0 .19 4)
  (capsule .16 -.11 0 .32 .03 0 .19 4)
  (capsule .32 .03 0 .46 .22 0 .19 4)
  (ink 250 238 22)
  (capsule -.46 .25 .02 -.32 .11 .02 .06 4)
  (capsule -.32 .11 .02 -.16 0 .02 .06 4)
  (capsule -.16 0 .02 0 -.03 .02 .06 4)
  (capsule 0 -.03 .02 .16 0 .02 .06 4)
  (capsule .16 0 .02 .32 .11 .02 .06 4)
  (capsule .32 .11 .02 .46 .25 .02 .06 4)
  (ink 255 226 40)
  (orb -.34 .08 .1 .045 4) (orb -.17 -.04 .1 .045 4) (orb 0 -.08 .1 .045 4) (orb .17 -.04 .1 .045 4) (orb .34 .08 .1 .045 4)
  (move 0 (* .035 (sin (* time 11))) 0
    (ink 250 238 22)
    (capsule -.46 .22 .02 -.32 -.04 .02 .06 4)
    (capsule -.32 -.04 .02 -.16 -.22 .02 .06 4)
    (capsule -.16 -.22 .02 0 -.28 .02 .06 4)
    (capsule 0 -.28 .02 .16 -.22 .02 .06 4)
    (capsule .16 -.22 .02 .32 -.04 .02 .06 4)
    (capsule .32 -.04 .02 .46 .22 .02 .06 4)
    (ink 255 226 40)
    (orb -.34 .02 .1 .045 4) (orb -.17 -.15 .1 .045 4) (orb 0 -.21 .1 .045 4) (orb .17 -.15 .1 .045 4) (orb .34 .02 .1 .045 4)))`;
// Blue Muppet (36, 2008): a blue ghost, two white scribbled eyes, a red line of a mouth, one hand held out and waving.
const BLUE_MUPPET = `; Blue Muppet
(move 0 (* .06 (sin (* time 4))) 0
  (ink 34 44 150)
  (orb 0 .16 0 .27 8)
  (capsule 0 .02 0 -.16 -.3 -.06 .34 6)
  (capsule -.16 -.3 -.06 -.36 -.56 -.14 .2 6)
  (ink 236 238 250)
  (orb -.11 .22 .21 .085 6)
  (orb .08 .22 .22 .085 6)
  (ink 34 44 150)
  (orb -.11 .22 .275 .04 6)
  (orb .08 .22 .285 .04 6)
  (ink 176 34 36)
  (slab -.15 .02 .2 .05 .06 .28)
  (ink 34 44 150)
  (move .12 -.06 .08
    (rotate z (* .3 (sin (* time 5)))
      (capsule 0 0 0 .34 .06 .12 .11 6)
      (slab .3 -.02 .06 .44 .12 .18)
      (slab .3 .12 .06 .34 .26 .18)
      (slab .36 .12 .06 .4 .22 .18)
      (slab .42 .1 .06 .46 .27 .18))))`;
// Walking Chili Dog (368, 2009): a long yellow dog on three green legs, an eye at each end, a small smile, a red hat.
const CHILI_DOG = `; Walking Chili Dog
(move 0 (* .03 (sin (* time 6))) 0
  (ink 244 236 96)
  (slab -.56 -.05 -.13 .56 .07 .13)
  (slab -.66 -.03 -.1 -.56 .06 .1)
  (slab .56 -.03 -.1 .68 .05 .1)
  (ink 20 18 14)
  (slab -.5 0 .13 -.46 .04 .15)
  (slab .44 .01 .13 .48 .05 .15)
  (slab -.03 -.03 .13 .05 -.015 .15)
  (ink 96 200 110)
  (orb -.02 .025 .14 .02 6)
  (orb .05 .025 .14 .02 6)
  (ink 206 62 28)
  (orb .1 .15 0 .1 6)
  (orb .17 .2 0 .08 6)
  (orb .12 .26 0 .07 6)
  (ink 92 214 110)
  (move -.3 -.05 0
    (rotate x (* .5 (sin (+ 0 (* time 6))))
      (capsule 0 0 0 0 -.36 0 .09 6)
      (slab -.045 -.42 -.05 .13 -.34 .05)))
  (move 0 -.05 0
    (rotate x (* .5 (sin (+ 2.1 (* time 6))))
      (capsule 0 0 0 0 -.36 0 .09 6)
      (slab -.045 -.42 -.05 .13 -.34 .05)))
  (move .3 -.05 0
    (rotate x (* .5 (sin (+ 4.2 (* time 6))))
      (capsule 0 0 0 0 -.36 0 .09 6)
      (slab -.045 -.42 -.05 .13 -.34 .05))))`;
// Kissy Tic (362, 2010): a black box that is nearly all eye, lashes like leaves along its top, thin legs under it.
const KISSY_TIC = `; Kissy Tic
(move 0 (* .04 (sin (* time 3))) 0
  (ink 14 14 16)
  (slab -.42 -.36 -.3 .42 .36 .3)
  (move 0 (* .02 (sin (* time 3))) 0
    (capsule -.3 .34 0 -.25 .62 0 .11 4)
    (capsule -.14 .34 0 -.07 .62 0 .11 4)
    (capsule .02 .34 0 .11 .62 0 .11 4)
    (capsule .18 .34 0 .29 .62 0 .11 4)
    (capsule .34 .34 0 .47 .62 0 .11 4))
  (move -.24 -.36 .1 (rotate x (* .35 (sin (+ 0 (* time 12)))) (capsule 0 0 0 0 -.24 0 .045 4)))
  (move -.08 -.36 .1 (rotate x (* .35 (sin (+ 1.6 (* time 12)))) (capsule 0 0 0 0 -.24 0 .045 4)))
  (move .08 -.36 .1 (rotate x (* .35 (sin (+ 3.2 (* time 12)))) (capsule 0 0 0 0 -.24 0 .045 4)))
  (move .24 -.36 .1 (rotate x (* .35 (sin (+ 4.8 (* time 12)))) (capsule 0 0 0 0 -.24 0 .045 4)))
  (ink 208 244 226)
  (move 0 .02 .3 (scale 1 .78 .25 (orb 0 0 0 .33 8)))
  (ink 124 112 246)
  (move (* .05 (sin (* time 1.7))) .02 .36
    (scale 1 .8 .3 (orb 0 0 0 .2 8))
    (ink 84 60 200)
    (orb -.13 .08 .03 .025 4) (orb -.02 .13 .03 .025 4) (orb -.12 -.07 .03 .025 4) (orb 0 -.12 .03 .025 4)
    (ink 14 14 16)
    (move .07 0 .05 (scale 1 .7 .3 (orb 0 0 0 .1 6)))
    (ink 240 244 255)
    (slab -.02 0 .07 .12 .012 .09))
  (ink 240 60 160)
  (orb .38 -.26 .3 .07 6))`;
// Onion (1396, 2008): two bulbs, the top a face with a hairy blue nose and a flame for hair, the lower asleep, and a small head on a neck looking on.
const ONION = `; Onion
(move 0 (* .08 (sin (* time 2))) 0
  (ink 252 214 226)
  (orb 0 -.42 0 .4 8)
  (orb 0 .34 0 .38 8)
  (ink 214 40 30)
  (slab -.15 -.07 -.12 .15 .01 .18)
  (ink 244 130 34)
  (slab -.04 -.16 .12 .04 -.07 .18)
  (move 0 .7 0
    (rotate z (* .12 (sin (* time 9)))
      (capsule 0 0 0 -.14 .26 0 .05 4)
      (capsule 0 0 0 -.05 .34 0 .05 4)
      (capsule 0 0 0 .06 .3 0 .05 4)
      (capsule 0 0 0 .16 .22 0 .05 4)))
  (ink 44 44 120)
  (capsule 0 .5 .34 0 .22 .42 .1 4)
  (ink 90 84 92)
  (capsule -.09 .44 .34 -.09 .14 .36 .025 4)
  (capsule .09 .44 .34 .09 .14 .36 .025 4)
  (ink 196 70 56)
  (orb -.2 .44 .3 .06 6)
  (orb .2 .44 .3 .06 6)
  (ink 60 150 70)
  (orb -.2 .44 .35 .025 4)
  (orb .2 .44 .35 .025 4)
  (ink 44 44 120)
  (orb 0 -.44 .4 .04 6)
  (ink 30 28 30)
  (slab -.13 -.33 .36 -.06 -.32 .4)
  (slab .06 -.33 .36 .13 -.32 .4)
  (capsule .26 .58 0 .5 .86 0 .06 4)
  (capsule -.36 -.3 0 -.56 -.2 0 .05 4)
  (capsule .36 -.3 0 .58 -.16 0 .05 4)
  (ink 252 232 224)
  (move .56 .92 0 (rotate z (* .25 (sin (* time 3))) (orb 0 0 0 .11 6) (ink 20 18 20) (orb .08 .04 .07 .025 4))))`;
// Fungushead (3046, 2014): a head lying over on its side on a green box, two ringed eyes one over the other and a third lower down, a grin of square teeth, mushrooms growing out of it. Off its box it loses an eye and cracks; what is left at the end is the third eye, with four of the teeth.
const FUNGUS_WHOLE = `; Fungushead
(ink 176 196 40)
(slab -.8 -1.5 -.7 .8 -.75 .7)
(ink 96 204 190)
(slab .1 -1.5 -.06 .22 1.45 .06)
(move 0 .1 0
  (rotate z (+ 1.2 (* .06 (sin (* time 2))))
    (ink 242 206 206)
    (orb 0 0 0 1 8)
    (ink 212 62 62) (orb -.36 .42 .78 .26 6) (ink 250 222 44) (orb -.36 .42 .86 .19 6) (ink 24 20 30) (orb -.36 .42 .96 .09 4)
    (ink 70 112 204) (orb .36 .42 .78 .26 6) (ink 250 152 34) (orb .36 .42 .86 .19 6) (ink 24 20 30) (orb .36 .42 .96 .09 4)
    (ink 120 96 190) (orb .42 -.14 .78 .17 6) (ink 214 60 70) (orb .42 -.14 .86 .12 6) (ink 24 20 30) (orb .42 -.14 .96 .06 4)
    (ink 24 20 30) (orb -.06 .08 .98 .07 4) (orb .08 .02 .98 .06 4)
    (ink 26 22 34) (slab -.58 -.78 .7 .58 -.38 .8)
    (ink 246 246 236) (slab -.5 -.72 .8 -.37 -.44 .85) (slab -.33 -.72 .8 -.19 -.44 .85) (slab -.15 -.72 .8 -.02 -.44 .85) (slab .02 -.72 .8 .15 -.44 .85) (slab .19 -.72 .8 .33 -.44 .85) (slab .37 -.72 .8 .5 -.44 .85)
    (ink 226 214 204) (capsule -.5 .85 0 -.74 1.3 0 .1 4) (ink 150 112 196) (orb -.74 1.3 0 .13 4)
    (ink 226 214 204) (capsule 0 1 0 0 1.46 0 .1 4) (ink 150 112 196) (orb 0 1.46 0 .13 4)
    (ink 226 214 204) (capsule .5 .85 0 .8 1.26 0 .1 4) (ink 150 112 196) (orb .8 1.26 0 .13 4)))`;
const FUNGUS_LOOSE = `; Fungushead loose
(move 0 (* .1 (sin (* time 5))) 0
  (rotate z (+ 1.2 (* .3 (sin (* time 2.5))))
    (scale .82
      (ink 232 190 196)
      (orb 0 0 0 1 8)
      (ink 212 62 62) (orb -.36 .42 .78 .26 6) (ink 250 222 44) (orb -.36 .42 .86 .19 6) (ink 24 20 30) (orb -.36 .42 .96 .09 4)
      (ink 24 20 30) (orb .36 .42 .8 .22 6)
      (ink 120 96 190) (orb .42 -.14 .78 .17 6) (ink 214 60 70) (orb .42 -.14 .86 .12 6) (ink 24 20 30) (orb .42 -.14 .96 .06 4)
      (ink 24 20 30) (slab -.05 -.1 .9 .05 .95 1.0)
      (ink 26 22 34) (slab -.66 -.78 .7 .66 -.38 .8)
    (ink 246 246 236) (slab -.58 -.72 .8 -.45 -.44 .85) (slab -.41 -.72 .8 -.28 -.44 .85) (slab -.24 -.72 .8 -.11 -.44 .85) (slab -.07 -.72 .8 .07 -.44 .85) (slab .11 -.72 .8 .24 -.44 .85) (slab .28 -.72 .8 .41 -.44 .85) (slab .45 -.72 .8 .58 -.44 .85)
      (ink 226 214 204) (capsule 0 1 0 0 1.46 0 .1 4) (ink 150 112 196) (orb 0 1.46 0 .13 4))))`;
const FUNGUS_EYE = `; Fungushead eye
(move 0 (* .06 (sin (* time 11))) 0
  (ink 120 96 190)
  (orb 0 0 0 .58 8)
  (ink 214 60 70)
  (orb 0 0 .3 .36 8)
  (ink 24 20 30)
  (move (* .08 (sin (* time 4))) 0 0 (orb 0 0 .56 .14 6))
  (ink 246 246 236)
  (slab -.42 -.62 .1 -.26 -.42 .3)
  (slab -.18 -.68 .1 -.02 -.46 .3)
  (slab .06 -.68 .1 .22 -.46 .3)
  (slab .3 -.62 .1 .46 -.42 .3)
  (ink 226 214 204)
  (capsule 0 .5 0 0 .78 0 .1 4)
  (ink 150 112 196)
  (orb 0 .82 0 .14 6))`;
export const DRAWN_ENEMIES = {
  skittlemouth: { id: 'skittlemouth', tier: 'fodder', name: 'Skittlemouth', drawing: 377, hp: 1, r: 0.42, pace: 1.2, move: 'weave', body: SKITTLEMOUTH },
  'blue-muppet': { id: 'blue-muppet', tier: 'fodder', name: 'Blue Muppet', drawing: 36, hp: 1, r: 0.42, pace: 1, move: 'swoop', body: BLUE_MUPPET },
  'chili-dog': { id: 'chili-dog', tier: 'tough', name: 'Walking Chili Dog', drawing: 368, hp: 3, r: 0.6, pace: 0.8, move: 'drift', body: CHILI_DOG },
  'kissy-tic': { id: 'kissy-tic', tier: 'tough', name: 'Kissy Tic', drawing: 362, hp: 3, r: 0.6, pace: 0.85, move: 'pulse', body: KISSY_TIC },
  onion: { id: 'onion', tier: 'elite', name: 'Onion', symbol: 'onion', drawing: 1396, hp: 8, r: 0.8, pace: 1.1, move: 'orbit', body: ONION },
  fungushead: {
    id: 'fungushead', tier: 'boss', name: 'Fungushead', symbol: 'fungushead', drawing: 3046,
    stages: [
      { name: 'whole', hp: 12, r: 1.5, move: 'drift', speed: 2.4, body: FUNGUS_WHOLE },
      { name: 'loose', hp: 8, r: 1.2, move: 'orbit', speed: 5, body: FUNGUS_LOOSE },
      { name: 'eye', material: 'core', hp: 4, r: 0.7, move: 'seek', speed: 6.5, body: FUNGUS_EYE },
    ],
  },
};
// 🎯 Their mission (match.mjs startMission), as jungle.mjs keeps the jungle's: who comes in each wave, and Fungushead to close the last.
export const DRAWN_MISSION = Object.freeze({ name: 'drawings', waves: 3, boss: 'fungushead',
  ladder: Object.freeze([['skittlemouth', 'skittlemouth', 'blue-muppet'], ['blue-muppet', 'chili-dog', 'skittlemouth', 'kissy-tic'], ['skittlemouth', 'kissy-tic', 'blue-muppet', 'chili-dog', 'onion']].map(Object.freeze)) });

// (code: each body published to AC's KidLisp store as @jeffrey, 2026-12-03, so an enemy is named by its $code in the world as a gun is: re-publish and change it when a body changes.)
export const ENEMIES = {
  ...JUNGLE_ENEMIES,
  ...DRAWN_ENEMIES,
  // Record zero: what the tower has always thrown. One round, and it is drawn by the page's own head (no body).
  head: { id: 'head', tier: 'fodder', name: 'red head', hp: 1, r: 0.42, move: 'seek', body: null, face: HEAD_FACE },
  // Fodder, the second kind: small and quick, and it does not come straight (it weaves across its way).
  gnat: { id: 'gnat', tier: 'fodder', name: 'gnat', hp: 1, r: 0.3, pace: 1.35, move: 'weave', body: GNAT, code: '4ai' },
  kite: { id: 'kite', tier: 'fodder', name: 'Ribbon Kite', hp: 1, r: 0.42, pace: 1, move: 'swoop', body: KITE, code: 'ld2', face: KITE_FACE, centerY: 0.42,
    voice: { wave: 'triangle', frequency: t => 370 + 105 * kiteStroke(t), gain: t => 0.53 + 0.38 * kiteStroke(t) } },
  // Tough: slow and heavy; three rounds, each of which stops in it.
  anvil: { id: 'anvil', material: 'iron', tier: 'tough', name: 'Anvil Jaw', hp: 3, r: 0.6, pace: 0.75, move: 'drift', body: ANVIL, code: 'dwc' },
  bell: { id: 'bell', material: 'brass', tier: 'tough', name: 'Toll Bell', hp: 3, r: 0.6, pace: 0.85, move: 'pulse', body: BELL, code: 'dpi', centerY: 0.42,
    voice: { wave: 'sine', frequency: t => 172 + 48 * bellStrike(t), gain: t => 0.12 + 1.4 * bellStrike(t) } },
  // Elite: named, with a bar of its own at the top while it is out; eight rounds; it goes round and comes in.
  bishop: { id: 'bishop', material: 'glass', tier: 'elite', name: 'Glass Bishop', symbol: 'skull', hp: 8, r: 0.8, pace: 1.1, move: 'orbit', body: BISHOP, code: 'uoc' },
  'brass-molar': {
    id: 'brass-molar', material: 'brass', tier: 'boss', name: 'Brass Molar', symbol: 'tooth',
    stages: [
      { name: 'whole', hp: 12, r: 1.5, move: 'drift', speed: 2.4, body: MOLAR_WHOLE, code: '7xv' },
      { name: 'cracked', hp: 8, r: 1.2, move: 'orbit', speed: 5, body: MOLAR_CRACKED, code: 'dc2' },
      { name: 'core', material: 'core', hp: 4, r: 0.7, move: 'seek', speed: 6.5, body: MOLAR_CORE, code: 'qhk' },
    ],
  },
};
export const BOSSES = ['brass-molar'];
// Which boss closes a wave, or null: every BOSS_EVERY-th wave has one, in turn.
export const bossFor = (wave) => (wave > 0 && wave % BOSS_EVERY === 0 ? BOSSES[(wave / BOSS_EVERY - 1) % BOSSES.length] : null);
// 🪜 What a wave is made of (the paper's ladder, by hand): wave n holds n + 1; the first two are fodder only; from the third, one in four is tough (four at the most); from the fifth one elite, from the ninth two; and fodder is never under half. From the second wave half the fodder are gnats. The order is the tower's: fodder first and mixed, the tough among them, an elite last. (`random`: the room's own, so a room's waves can be told again.)
export function waveOf(wave, count = wave + 1, random = Math.random) {
  let elite = wave >= 9 ? 2 : wave >= 5 ? 1 : 0, tough = wave >= 3 ? Math.min(4, Math.max(1, Math.floor(count / 4))) : 0;
  while (elite + tough > count / 2 && tough > 0) tough--;
  while (elite > count / 2 && elite > 0) elite--;
  const fodder = count - elite - tough, list = [];
  for (let n = 0; n < fodder; n++) {
    if (wave >= 3 && n % 4 === 2) list.push('kite');
    else list.push(wave >= 2 && n % 2 === 1 ? 'gnat' : 'head');
  }
  for (let n = 0; n < tough; n++) {
    const kind = wave >= 4 && (wave + n) % 2 === 0 ? 'bell' : 'anvil';
    list.splice(Math.min(list.length, 1 + Math.floor(random() * list.length)), 0, kind);
  }
  for (let n = 0; n < elite; n++) list.push('bishop');
  return list;
}
// 🎯 A mission's own waves (match.mjs startMission): `ladder` names who comes in each wave, in order, and `boss` who closes the last. One with neither meets the tower's.
export const missionWave = (mission, wave, count, random) => mission?.ladder?.[wave - 1]?.slice() || waveOf(wave, count, random);
export const missionBoss = (mission, wave) => (mission?.boss ? (wave === mission.waves ? mission.boss : null) : bossFor(wave));

// Non-flying enemy contacts in the same [id, x, y, z, yaw, kind] format as flying encounters.
export function groundContacts(robots, patrol, neighbors) {
  const rows=[];
  for (const bot of robots || []) rows.push([bot.id,bot.x,bot.y,0,0,'robot']);
  for (const s of patrol?.soldiers || []) if (patrol.phase==='active' && s.hp>0) rows.push([s.id,s.x,s.y,s.z,s.yaw,'soldier']);
  for (const b of neighbors || []) if (/^z[0-9]+$/.test(b.id)) rows.push([b.id,b.x,b.y,b.z,b.yaw,'zombie']);
  return rows;
}
