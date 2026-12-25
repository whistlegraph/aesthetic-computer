// 🐈 Raxcat's four bodies, in KidLisp: lying, sitting, on her feet and
// thrown about (raxcat.mjs POSE). Each is three objects drawn at one place, a trunk with
// its legs, a head and a tail, since one object holds 512 triangles and
// sixteen levels of joints (RAXCAT_BODIES, RAXCAT_LIFT). Her coat is a running
// piece worn as a living skin, so her stripes never hold still (RAXCAT_COAT).
// Each part reads what she is doing through the creature states
// (object-language.mjs BODY_STATES), as the page keeps them:
//   speed     metres a second: her legs, her spine, and how her tail is carried
//   distance  metres walked: the step she is on, so a still cat has still legs
//   hit       seconds since a hand left her: 0 while she purrs
//   hurt      1 while she swats: ears flat, mouth open, a paw up, tail bristling
//   look      where the one watching her is, left (+) or right: her head and eyes turn there
//   temper    0 at ease … 1 out of patience: her tail lashes harder the nearer she is to a swat
//   voice     how far her mouth is open as she calls
// She faces +z and stands on y = 0.
// 🧶 Her coat is a piece of her own: four lines a frame thrown across white,
// black, grey or white again, and gone soft, so the ginger shows through with
// markings that drift. (Chosen by eye from six in the real view: the darker
// ones made a brown cat.) It is kept here so that she is marked with no
// network (texture-loaders.mjs).
export const RAXCAT_COAT = Object.freeze({ code: 'raxcat', source: 'white, ink (? black gray white white), line, line, line, line, blur 2' });
const COAT = `(material $${RAXCAT_COAT.code}) (ink 255 172 78)`;
const CREAM = '(material plain) (ink 255 236 214)';
const DARK = '(material plain) (ink 34 22 20)';
// Every part is written this far up and drawn this far down. (A part whose
// joints could carry it under the ground is otherwise lifted by the dialect,
// each by its own amount and at the cost of two levels of joints.)
export const RAXCAT_LIFT = 1;
// What every part works out first: her purr, her step, how hard she is going, a blink now and then (and her eyes
// shut while she purrs), her pupils round when she runs or swats, how hard her tail beats, and which way each ear is turned.
const LETS = `(let purr (max 0 (- 1 (* .5 hit))))
(let stride (* 9 distance))
(let go (min 1 (* 2 speed)))
(let lope (min 1 (/ speed 6)))
(let blink (max purr (max 0 (- (* 100 (sin (* .8 time))) 99))))
(let wide (max hurt (min 1 (* .5 speed))))
(let lash (+ (* .55 temper) (* .5 hurt)))
(let ear-l (+ (* -.4 look) (* -.5 (max 0 (- (* 30 (sin (* 1.1 time))) 29)))))
(let ear-r (+ (* .4 look) (* .5 (max 0 (- (* 30 (sin (+ 3 (* 1.1 time)))) 29)))))`;
// 🫧 She is made of round things (2026-12-22, @jeffrey: "more furry and less
// boxy … soft and fluffffy"): balls, balls pulled long, and rods. `(fur
// length …)` round a part says how long her fur is there, and the page grows
// it in soft shells (fur.mjs): long on her body and tail, short on her face so
// her eyes are not lost in it.
// 🦴 And she has bones (2026-12-22, @jeffrey: "a more complex bone structure
// with more joints and more realistic cat face … more expressssssive tail!"):
// a shoulder and an elbow, a hip, a knee and a hock, a spine that bends when
// she runs, a neck that turns her head to whoever is watching, a jaw, lids,
// ears that turn each on its own, and six bones of tail.
const ball = (x, y, z, r, sides = 8) => `(orb ${x} ${y} ${z} ${r} ${sides})`;
const egg = (x, y, z, sx, sy, sz, r, sides = 8) => `(move ${x} ${y} ${z} (scale ${sx} ${sy} ${sz} (orb 0 0 0 ${r} ${sides})))`;
const rod = (x, y, z, w, sides = 6) => `(capsule 0 0 0 ${x} ${y} ${z} ${w} ${sides})`;
const fur = (length, ...forms) => `(fur ${length} ${COAT} ${forms.join(' ')})`;
// (Her pale parts wear her coat too, so that they are furred: her muzzle, her chin, her paws.)
const pale = (...forms) => `(fur ${FLUFF.pale} (material $${RAXCAT_COAT.code}) (ink 255 240 222) ${forms.join(' ')})`;
const FLUFF = { body: .075, tail: .08, leg: .034, face: .024, cheek: .055, ear: .014, pale: .016 };
const part = (name, lets, ...forms) => `; Raxcat, ${name}\n${LETS}\n${lets}\n(move 0 ${RAXCAT_LIFT} 0\n  ${forms.join('\n  ')})`;

// 😺 Her head about its own middle, the nose along +z.
// `asleep`: her lids stay down.
const HEAD = `
  ${fur(FLUFF.face, egg(0, 0, 0, 1.1, .92, 1, .095), egg(0, -.004, .082, .85, .7, 1.05, .042, 4))}
  ${fur(FLUFF.cheek, ball(-.07, -.04, .0, .055, 6), ball(.07, -.04, .0, .055, 6))}
  ; Her ears: each turns on its own now and then, and both go flat when she swats.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (let back (* -1.1 hurt))
    (let turn (+ (* side ear-r) (* (- 1 side) ear-l)))
    (move (* .062 s) .072 -.012
      (rotate z (* -.22 s)
        (rotate x back
          (rotate y turn
            ${fur(FLUFF.ear, '(scale 1 1.6 .45 (orb 0 .03 0 .037 4))')}
            (material plain) (ink 255 168 182)
            (scale .58 1.2 .3 (orb 0 .05 .028 .03 4)))))))
  ; Her muzzle: two pads, a nose, and a jaw that drops when she hisses or calls.
  ${pale(ball(-.023, -.04, .088, .033, 6), ball(.023, -.04, .088, .033, 6))}
  (material plain) (ink 238 112 146)
  ${egg(0, -.014, .123, 1.25, .8, .7, .014, 4)}
  (ink 120 22 40)
  ${ball(0, -.056, .075, .022, 4)}
  (move 0 -.05 .04
    (rotate x (+ (* .55 hurt) (* .5 voice))
      ${pale(egg(0, -.02, .04, 1.15, .7, 1.1, .03, 4))}))
  ; Her eyes: a dark rim, an iris that keeps its own light, a slit that goes round when she is wound up, and a lid.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (let glance (* .007 look))
    (move (* .043 s) .024 .078
      (rotate z (* .08 s)
        ${DARK}
        (scale 1.2 1.14 .5 (orb 0 0 0 .027 6))
        (material emissive) (ink 186 236 120)
        (move 0 0 .006 (scale 1.1 1.06 .5 (orb 0 0 0 .025 8)))
        ${DARK}
        (move glance 0 .0165 (scale .3 1.15 .4 (orb 0 0 0 .019 4)))
        (move glance 0 (- .017 (* .02 (- 1 wide))) (scale .85 .9 .4 (orb 0 0 0 .019 6)))
        ; (Her lid is kept inside her head and comes down over the eye.)
        ${COAT}
        (move 0 (* .014 (- 1 blink)) (- .01 (* .034 (- 1 blink))) (scale 1.3 1.2 .6 (orb 0 0 0 .027 6))))))
  ; Her whiskers, which she shakes when she purrs.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (move (* .04 s) -.04 .092
      (rotate z (* .18 s purr (sin (* 31 time)))
        (material plain) (ink 255 255 255)
        (capsule 0 0 0 (* .082 s) .022 -.02 .005 3)
        (capsule 0 0 0 (* .09 s) -.002 -.026 .005 3)
        (capsule 0 0 0 (* .078 s) -.026 -.018 .005 3))))`;
// Her head on her neck at x, y, z: it turns to who is watching, dips, and rubs from side to side under a hand.
const headAt = (x, y, z, nod) => `
  (move ${x} ${y} ${z}
    (rotate y (* .75 look)
      (rotate x ${nod}
        (rotate z (* .32 purr (sin (* 5 time)))
          ${HEAD}))))`;

// 🐾 Her tail: six bones from its root, along -z before it bends. They take turns: one swings from side to side
// and the next curls, so a wave runs down it and its end can hook. `swing` and `curl` are the angle at bone k
// (0, 1, 2 from the root) of each kind.
const BONE = .072;
const bone = (k) => fur(FLUFF.tail, rod(0, 0, -BONE, `(- .082 (* .009 ${k}))`), `(orb 0 0 ${-BONE} (- .04 (* .0045 ${k})) 4)`);
// (`lift` and `turn` are how the whole tail is carried, at its root: up or down, and round to one side.)
const tail = (x, y, z, lift, turn, swing, curl) => `
  (move ${x} ${y} ${z}
    (chain 3 k
      (rotate x (+ (* ${lift} (- 1 (min 1 k))) ${curl})
        ${bone('(* 2 k)')}
        (move 0 0 ${-BONE}
          (rotate y (+ (* ${turn} (- 1 (min 1 k))) ${swing})
            ${bone('(+ 1 (* 2 k))')}
            (move 0 0 ${-BONE} next))))))`;
// A slow wave when she is at ease, a fast one as her temper goes, and a shudder when she swats.
const SLOW = '(* .13 (sin (- (* 1.7 time) (* 1.3 k))))', FAST = '(* lash (sin (- (* 9 time) (* 1.5 k))))', SHUDDER = '(* .3 hurt (sin (- (* 27 time) (* 2 k))))';

// One front leg: a shoulder and an elbow. `arm` and `fore` are the names of its two angles.
const frontLeg = (x, y, z, arm, fore) => `
    (move ${x} ${y} ${z}
      (rotate x ${arm}
        ${fur(FLUFF.leg, rod(0, -.13, 0, .074), ball(0, -.13, 0, .034, 4))}
        (move 0 -.13 0
          (rotate x ${fore}
            ${fur(FLUFF.leg, rod(0, -.15, 0, .058))}
            ${pale(egg(0, -.155, .014, 1, .65, 1.3, .04, 6))}))))`;
// One hind leg: a hip, a knee and a hock.
const hindLeg = (x, y, z, thigh, shin, hock) => `
    (move ${x} ${y} ${z}
      (rotate x ${thigh}
        ${fur(FLUFF.leg, rod(0, -.12, 0, .09), ball(0, -.12, 0, .04, 4))}
        (move 0 -.12 0
          (rotate x ${shin}
            ${fur(FLUFF.leg, rod(0, -.13, 0, .064), ball(0, -.13, 0, .03, 4))}
            (move 0 -.13 0
              (rotate x ${hock}
                ${fur(FLUFF.leg, rod(0, -.09, 0, .052))}
                ${pale(egg(0, -.095, .014, 1, .65, 1.3, .04, 6))}))))))`;

// 🚶 On her feet. Everything hangs from the middle of her spine, which is .33 up and rises a little with each step.
// The half in front of it and the half behind bend against each other when she runs.
const UP = `(move 0 (+ ${RAXCAT_LIFT + .338} (* .02 go (abs (sin stride)))) 0`;
const STAND_LETS = '(let bend (* .13 lope (sin stride)))';
const STAND = [
  `; Raxcat, on her feet\n${LETS}\n${STAND_LETS}\n${UP}
  ${fur(FLUFF.body, egg(0, -.005, -.04, 1, .95, 1.45, .1))}
  (rotate x bend
    ${fur(FLUFF.body, egg(0, 0, .13, 1, 1.05, 1.25, .108), ball(0, .035, .2, .098, 6), egg(0, .085, .29, 1, 1, 1.2, .074, 6))}
    ; Her front legs step in turn, and one of them is a paw when she swats.
    (repeat 2 side
      (let phase (+ stride (* pi side)))
      (let up (* go (max 0 (cos phase))))
      (let paw (* hurt side (abs (sin (* 18 time)))))
      (let arm (- (+ .25 (* .5 go (sin phase))) (* 1.5 paw)))
      (let fore (- -.4 (+ (* .7 up) (* .4 paw))))
      ${frontLeg('(- (* side .14) .07)', -.03, .17, 'arm', 'fore')}))
  (rotate x (* -1 bend)
    ${fur(FLUFF.body, ball(0, 0, -.2, .115, 6))}
    ; Her hind legs, each with the front leg across from it.
    (repeat 2 side
      (let phase (+ stride (* pi (- 1 side))))
      (let up (* go (max 0 (cos phase))))
      (let thigh (+ -.45 (* .5 go (sin phase))))
      (let shin (+ .95 (* .6 up)))
      (let hock (- -.75 (* .35 up)))
      ${hindLeg('(- (* side .15) .075)', 0, -.2, 'thigh', 'shin', 'hock')})))`,
  `; Raxcat's head, on her feet\n${LETS}\n${STAND_LETS}\n${UP}
  (rotate x bend
    ${headAt(0, .125, .385, '(- (* .12 purr) (* .1 lope))')}))`,
  // Her tail is up when she walks, with a hook at its end, and streams out behind her when she runs.
  `; Raxcat's tail, on her feet\n${LETS}
  ${tail(0, `(+ ${RAXCAT_LIFT + .388} (* .02 go (abs (sin stride))))`, -.3, '(- 1.2 (* 1.05 lope))', '(* .2 (sin (* 1.3 time)))', `(+ ${SLOW} ${FAST} ${SHUDDER})`, '(* (- 1 lope) (+ .1 (* .3 purr)) (+ k .5))')}`,
];

// 🪑 Sitting: her haunches down, her front legs straight, her tail round her feet. It thumps the floor as her temper goes.
const SIT = [
  part('sitting', '',
    fur(FLUFF.body, egg(0, .115, -.1, 1.15, .92, 1.25, .125), egg(0, .27, 0, 1, 1.5, 1, .105), ball(0, .33, .07, .09), egg(0, .43, .11, 1, 1.1, 1, .07, 6)),
    `(repeat 2 side
      (let paw (* hurt side (abs (sin (* 18 time)))))
      (let arm (- -.1 (* 1.7 paw)))
      (let fore (- .2 (* .5 paw)))
      ${frontLeg('(- (* side .124) .062)', .31, .1, 'arm', 'fore')})`,
    pale(egg(-.1, .028, .06, 1, .65, 1.5, .04, 6), egg(.1, .028, .06, 1, .65, 1.5, .04, 6))),
  part('head, sitting', '', headAt(0, .51, .15, '(* .14 purr)')),
  `; Raxcat's tail, sitting\n${LETS}\n(let thump (* temper (max 0 (sin (* 7 time)))))
  ${tail(0, RAXCAT_LIFT + .05, -.2, '(* .22 thump)', '(+ 1.15 (* .12 (sin (* 1.1 time))))', `(+ .5 (* .5 k ${SLOW}) ${FAST})`, '(+ (* .2 thump) (* .12 hurt))')}`,
];

// 💤 Lying: a loaf on the rail, her paws tucked, her eyes shut. Her side rises as she breathes and the end of her
// tail twitches in her sleep.
const LOAF_LETS = '(let blink 1)\n(let breath (* .006 (sin (* 1.8 time))))';
const LOAF = [
  `; Raxcat, lying\n${LETS}\n${LOAF_LETS}
(move (* .004 purr (sin (* 70 time))) (+ ${RAXCAT_LIFT + .008} breath) 0
  ${fur(FLUFF.body, egg(0, .115, -.04, 1.15, .88, 2.05, .13), ball(0, .125, .17, .11), ball(-.085, .09, -.17, .088, 6), ball(.085, .09, -.17, .088, 6))}
  ${pale(egg(-.062, .03, .31, 1, .72, 1.5, .038, 6))}
  (move .062 .03 .29
    (rotate x (* -1.3 hurt (abs (sin (* 18 time))))
      ${pale(egg(0, 0, .02, 1, .72, 1.5, .038, 6))})))`,
  `; Raxcat's head, lying\n${LETS}\n${LOAF_LETS}
(move (* .004 purr (sin (* 70 time))) (+ ${RAXCAT_LIFT + .008} breath) 0
  ${headAt(0, .21, .34, '(+ .12 (* .1 purr))')})`,
  `; Raxcat's tail, lying\n${LETS}\n(let dream (* .35 (max 0 (sin (* .6 time))) (sin (* 7 time))))
  ${tail(.12, RAXCAT_LIFT + .05, -.25, 0, 2.55, `(+ .3 (* .5 k dream) (* .4 ${FAST}))`, '(* .1 k dream)')}`,
];

// 🤸 Thrown (raxcat.mjs MOOD.tumble): nothing in her is held. The page turns her end over end about her middle, which is RAXCAT_MIDDLE up, and lays
// her on her side when she stops (view.mjs); here every leg, her neck and her tail swing late. The creature states say how she is flying:
//   speed   how hard her limbs are thrown about, 0 … 1     look  how far they trail behind her (a spring)
//   temper  0 in the air … 1 flat out: her eyes shut, till she opens her mouth
export const RAXCAT_MIDDLE = RAXCAT_LIFT + 1; // (high enough that no swing of a limb could carry it under the ground: see RAXCAT_LIFT)
const RAG_LETS = `(let wild (min 1 speed))
(let purr 0) (let blink (* temper (- 1 voice))) (let wide 1) (let lash 0) (let ear-l (* .9 look)) (let ear-r (* -.7 look))`;
const flail = (rate, phase, size) => `(* ${size} wild (sin (+ ${phase} (* ${rate} time))))`;
const LIMP = [
  `; Raxcat, thrown\n${RAG_LETS}\n(move 0 ${RAXCAT_MIDDLE} 0
  ${fur(FLUFF.body, egg(0, -.005, 0, 1, .95, 1.5, .1))}
  (rotate x (+ (* .4 look) ${flail(9, 0, .28)})
    ${fur(FLUFF.body, egg(0, 0, .15, 1, 1.05, 1.25, .108), ball(0, .035, .21, .098, 6), egg(0, .085, .3, 1, 1, 1.2, .074, 6))}
    (repeat 2 side
      (let arm (+ (* -1.5 wild) (* -1.1 look) (* 1.3 wild (sin (+ (* 2.4 side) (* 15 time))))))
      (let fore (+ -.5 (* .9 look) (* .9 wild (sin (+ 1 (* 2 side) (* 19 time))))))
      ${frontLeg('(- (* side .17) .085)', -.03, .19, 'arm', 'fore')}))
  (rotate x (+ (* -.4 look) ${flail(9, 1.6, .28)})
    ${fur(FLUFF.body, ball(0, 0, -.16, .115, 6))}
    (repeat 2 side
      (let thigh (+ (* 1.2 wild) (* 1.1 look) (* 1.2 wild (sin (+ 1.3 (* 2.7 side) (* 14 time))))))
      (let shin (+ .5 (* .6 look) (* .8 wild (sin (+ (* 2 side) (* 18 time))))))
      (let hock (+ -.4 (* .7 wild (sin (+ 2 side (* 21 time))))))
      ${hindLeg('(- (* side .17) .085)', 0, -.17, 'thigh', 'shin', 'hock')})))`,
  `; Raxcat's head, thrown\n${RAG_LETS}\n(move 0 ${RAXCAT_MIDDLE + .12} .39
  (rotate x (+ (* .8 look) ${flail(12, .7, .5)})
    ${HEAD}))`,
  `; Raxcat's tail, thrown\n${RAG_LETS}
  ${tail(0, RAXCAT_MIDDLE + .05, -.26, '(+ .3 (* .6 look))', flail(8, 0, .9), `(* .55 wild (sin (- (* 16 time) (* 1.6 k))))`, `(+ (* .35 look) (* .5 wild (sin (- (* 13 time) k))))`)}`,
];

// Her bodies by raxcat.mjs POSE: each a trunk, a head and a tail.
export const RAXCAT_BODIES = Object.freeze([LOAF, SIT, STAND, LIMP].map(Object.freeze));
