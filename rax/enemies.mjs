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
const IDOL_WHOLE = `; Moss Idol
(move 0 (* .08 (sin (* time 2))) 0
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
(move 0 (* .1 (sin (* time 5))) 0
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
(move 0 (* .06 (sin (* time 11))) 0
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
// (code: each body published to AC's KidLisp store as @jeffrey, 2026-12-03, so an enemy is named by its $code in the world as a gun is: re-publish and change it when a body changes.)
export const ENEMIES = {
  ...JUNGLE_ENEMIES,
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
