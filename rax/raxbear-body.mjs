// 🐻 Raxbear's four bodies, in KidLisp: lying, sitting, on her feet and thrown
// about (raxbear.mjs POSE). She is a grizzly (2026-12-29, @jeffrey: "replace
// the cat with a grizzly bear … a nice realistic grizzly"), and is written at
// her own size, in metres: a metre at the shoulder, two from nose to rump.
// Each body is three objects drawn at one place, since one object holds 512
// triangles: her trunk with her hind legs, her head, and her forequarters (the
// hump, the neck and the front legs with their claws).
// Each part reads what she is doing through the creature states
// (object-language.mjs BODY_STATES), as the page keeps them:
//   speed     metres a second: her legs, her roll, and how low she carries her head
//   distance  metres walked: the step she is on, so a still bear has still legs
//   hit       seconds since a hand left her: 0 while she is content
//   hurt      1 while she swats: ears back, mouth open, a paw up
//   look      where the one watching her is, left (+) or right: her head and eyes turn there
//   temper    0 at ease … 1 out of patience: her head goes down and her lip lifts
//   voice     how far her mouth is open as she calls
//   sway, sag, surge   where her loose hide has swung to, on its springs: to a side, down, and fore or aft
// She faces +z and stands on y = 0.
// 🧶 Her coat is a piece of her own, worn as a living skin so that she is
// furred (fur.mjs): soft pale lines over white, blurred a long way, so the
// brown under it is grizzled and never flat. It is kept here so that she is
// marked with no network (texture-loaders.mjs).
export const RAXBEAR_COAT = Object.freeze({ code: 'raxbear', source: 'white, ink (? gray white white white), line, line, line, blur 4' });
const SKIN = `(material $${RAXBEAR_COAT.code})`;
// A grizzly is not one brown: dark legs and belly, a browner trunk, and the
// pale tips of the long hair over the hump, the neck and the shoulders that it
// is named for. Her muzzle is tan.
const TONE = { trunk: '112 78 48', dark: '80 54 36', tip: '164 128 86', face: '128 92 58', tan: '190 152 108', ear: '92 62 40' };
const BLACK = '(material plain) (ink 22 17 16)';
const CLAW = '(material plain) (ink 226 214 188)';
// Every part is written this far up and drawn this far down, so that no
// joint could carry it under the ground (where the dialect would lift it).
export const RAXBEAR_LIFT = 2;
// What every part works out first: how content she is, her step, how hard she
// is going, a slow blink, and what each ear is doing.
// (Radians of her step to a metre: a foot comes down each time it passes a half turn. The page counts them: view.mjs catShown.)
export const RAXBEAR_STRIDE = 4.6;
const LETS = `(let calm (max 0 (- 1 (* .5 hit))))
(let stride (* ${RAXBEAR_STRIDE} distance))
(let go (min 1 (* .9 speed)))
(let lope (min 1 (/ speed 7)))
(let blink (max (* .7 calm) (max 0 (- (* 60 (sin (* .7 time))) 59))))
(let snarl (max hurt (* temper temper)))
(let ear-l (+ (* -.3 look) (* -.5 (max 0 (- (* 30 (sin (* .9 time))) 29)))))
(let ear-r (+ (* .3 look) (* .5 (max 0 (- (* 30 (sin (+ 3 (* .9 time)))) 29)))))`;
const ball = (x, y, z, r, sides = 8) => `(orb ${x} ${y} ${z} ${r} ${sides})`;
const egg = (x, y, z, sx, sy, sz, r, sides = 8) => `(move ${x} ${y} ${z} (scale ${sx} ${sy} ${sz} (orb 0 0 0 ${r} ${sides})))`;
const rod = (x, y, z, w, sides = 6) => `(capsule 0 0 0 ${x} ${y} ${z} ${w} ${sides})`;
// How long her hair is: a ruff at the neck and the hump, close on her face and feet.
const FLUFF = { body: .085, hump: .12, hang: .17, leg: .05, foot: .025, face: .02, cheek: .07, ear: .022, muzzle: .012 };
// 🫠 Her hide is loose on her (2026-12-29, @jeffrey: "i wish we could volemetrically do the bear skin so its like hanging"). A
// grizzly's skin is a size too big: it hangs under her belly, in a fold in front of each hind leg, in a dewlap under her neck and
// in a fringe behind each elbow, and all of it swings a moment after the body that carries it. `slack` hangs a mass of it from
// the place x, y, z: it swings from side to side by `sway` and fore and aft by `swing`, and its long hair hangs from it (fur.mjs).
// 🦴 She is a skeleton with that hide hung on it and the fur on the hide ("on theh skeleton", "then fur on that", "so its movement
// had more weight and hsakiness", "and looked less like w wooden puppet"). The bones are the parts her step moves. The hide is on
// springs the page keeps (`sway`, `sag`, `surge`: view.mjs catShown), which her bones shake: a footfall drops it and throws it to
// a side, a turn leaves it behind, a stop carries it on, and it rings a few times after each before it is still.
const slack = (x, y, z, sway, swing, tone, ...forms) => `
    (move ${x} ${y} ${z}
      (rotate z ${sway}
        (rotate x ${swing}
          ${fur(FLUFF.hang, tone, ...forms)})))`;
// What the springs say, as a mass reads it. At rest it only breathes.
const HANG_LETS = `(let swing (+ (- surge 1) (* .012 (sin (* 1.3 time)))))
(let drop (* -.1 sag))`;
const fur = (length, tone, ...forms) => `(fur ${length} ${SKIN} (ink ${TONE[tone]}) ${forms.join(' ')})`;

// 🐻 Her head about the middle of her skull, the nose along +z: broad between
// the ears, a brow that drops to a long muzzle (the dish of a grizzly's face),
// small eyes set close under it, round ears wide apart, and a ruff at each
// cheek that makes her face a disc.
const HEAD = `
  ${fur(FLUFF.face, 'face', egg(0, 0, 0, 1.16, .98, 1.08, .15), egg(0, .035, .1, 1.05, .62, .8, .105, 6))}
  ${fur(FLUFF.cheek, 'tip', ball(-.135, -.06, -.02, .085, 6), ball(.135, -.06, -.02, .085, 6))}
  ; Her ears: small, round and far apart. Each turns on its own now and then, and both go back when she swats.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (let turn (+ (* side ear-r) (* (- 1 side) ear-l)))
    (move (* .128 s) .128 -.05
      (rotate z (* -.3 s)
        (rotate x (* -.9 snarl)
          (rotate y turn
            ${fur(FLUFF.ear, 'ear', '(scale 1 1.05 .5 (orb 0 .03 0 .052 6))')}
            ${BLACK}
            (scale .6 .7 .3 (orb 0 .03 .022 .045 4)))))))
  ; Her muzzle: long, square at the end and paler than her face, with a black nose that is most of its end.
  ${fur(FLUFF.muzzle, 'tan', egg(0, -.05, .19, .8, .66, 1.3, .088))}
  ${BLACK}
  ${egg(0, -.022, .298, 1.3, .85, .7, .034, 6)}
  ; Her lip lifts off her teeth when she has had enough.
  (move 0 (- -.078 (* .012 snarl)) .25
    (material plain) (ink 238 232 214)
    (capsule -.034 0 0 -.034 -.03 0 .018 3)
    (capsule .034 0 0 .034 -.03 0 .018 3))
  ; Her jaw drops when she swats or calls.
  (move 0 -.075 .06
    (rotate x (+ (* .5 snarl) (* .55 voice))
      ${fur(FLUFF.muzzle, 'tan', egg(0, -.03, .11, .72, .42, 1.25, .08, 6))}
      (material plain) (ink 120 34 44)
      ${egg(0, -.004, .1, .5, .2, 1.1, .07, 4)}))
  ; Her eyes: small and dark with a brown iris, and a lid. (No light of their own: lit, they were two coals.)
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (let glance (* .004 look))
    (let shut (- 1 blink))
    (move (* .068 s) .032 .136
      ${BLACK}
      (scale 1.15 1 .55 (orb 0 0 0 .026 6))
      (material plain) (ink 74 44 22)
      (move glance 0 .008 (scale 1 1 .5 (orb 0 0 0 .019 6)))
      ${BLACK}
      (move glance 0 .014 (scale 1 1 .4 (orb 0 0 0 .011 4)))
      ; (Her lid is kept inside her head and comes down over the eye.)
      ${SKIN} (ink ${TONE.face})
      (move 0 (* .014 shut) (- .008 (* .034 shut)) (scale 1.3 1.15 .6 (orb 0 0 0 .026 6)))))`;
// Her head on her neck at x, y, z: it turns to who is watching and dips. (A grizzly's head is a third of a metre across: HEAD is written small and drawn this much larger.)
const HEAD_SIZE = 1.24;
const headAt = (x, y, z, nod) => `
  (move ${x} ${y} ${z}
    (rotate y (+ (* .6 look) (* .35 sway))
      (rotate x (+ ${nod} (* .45 (- surge 1)) (* -.22 sag))
        (scale ${HEAD_SIZE} ${HEAD_SIZE} ${HEAD_SIZE}
          ${HEAD}))))`;

// 🐾 One front leg: a shoulder, an elbow and a wrist. `arm` and `fore` are the names of its two angles.
// Her front feet are broad, and carry the long pale claws a grizzly digs with.
const A = .34, F = .31;
const frontLeg = (x, y, z, arm, fore) => `
    (move ${x} ${y} ${z}
      (rotate x ${arm}
        ${fur(FLUFF.leg, 'dark', rod(0, -A, 0, .23, 8), ball(0, -A, 0, .1, 4))}
        (move 0 ${-A} 0
          (rotate x ${fore}
            ${fur(FLUFF.leg, 'dark', rod(0, -F + .04, 0, .18))}
            ${fur(FLUFF.foot, 'dark', egg(0, -F, .035, 1.15, .52, 1.4, .09, 6))}
            ${CLAW}
            (repeat 4 toe
              (let tx (- (* .046 toe) .069))
              (capsule tx ${-F - .012} .14 tx ${-F - .04} .215 .02 3))))))`;
// One hind leg: a hip, a knee and a hock. She walks on the whole of her hind foot, as a person does.
const T = .3, S = .28, H = .14;
const hindLeg = (x, y, z, thigh, shin, hock) => `
    (move ${x} ${y} ${z}
      (rotate x ${thigh}
        ${fur(FLUFF.leg, 'trunk', rod(0, -T, 0, .33, 8), ball(0, -T, 0, .11, 4))}
        (move 0 ${-T} 0
          (rotate x ${shin}
            ${fur(FLUFF.leg, 'dark', rod(0, -S, 0, .19))}
            (move 0 ${-S} 0
              (rotate x ${hock}
                ${fur(FLUFF.leg, 'dark', rod(0, -H + .03, 0, .15))}
                ${fur(FLUFF.foot, 'dark', egg(0, -H, .05, 1.1, .48, 1.75, .09, 6))}
                ${CLAW}
                (repeat 3 toe
                  (let tx (- (* .05 toe) .05))
                  (capsule tx ${-H - .012} .19 tx ${-H - .03} .24 .018 3))))))))`;

// 🚶 On her feet. Everything hangs from the middle of her spine, which is .84 up. She rolls from side to side as
// she walks (the legs of one side go nearly together), and the half in front of the middle and the half behind
// bend against each other when she runs.
const SPINE = RAXBEAR_LIFT + .84;
// (Her whole weight comes down on each foot: she dips as her hide does, a third as far.)
const RISE = `(+ ${SPINE} (* .025 go (abs (sin stride))) (* .035 sag))`;
const UP = `(move 0 ${RISE} 0\n(rotate z roll`;
const STAND_LETS = `(let bend (* .16 lope (sin (* 2 stride))))
(let roll (+ (* .075 go (- 1 lope) (sin stride)) (* -.12 sway)))
(let breath (* .008 (sin (* 1.4 time))))
${HANG_LETS}`;
const STAND = [
  `; Raxbear, on her feet\n${LETS}\n${STAND_LETS}\n${UP}
  ${fur(FLUFF.body, 'trunk', `(move 0 (+ -.08 breath) -.02 (scale 1.08 1.05 1.36 (orb 0 0 0 .33 8)))`)}
  ; Her belly hangs under her, and swings and drops with her step.
  ${slack(0, '(- -.2 drop)', -.04, 'sway', 'swing', 'dark', egg(0, -.16, 0, 1.02, .66, 1.55, .27))}
  (rotate x (* -1 bend)
    ${fur(FLUFF.body, 'trunk', egg(0, -.05, -.44, 1.04, 1.02, 1.1, .335))}
    ; The fold of hide in front of each hind leg.
    ${slack(-.25, -.14, -.2, '(* .7 sway)', '(* -1 swing)', 'trunk', egg(0, -.14, 0, .55, 1.05, 1.15, .16, 6))}
    ${slack(.25, -.14, -.2, '(* .7 sway)', '(* -1 swing)', 'trunk', egg(0, -.14, 0, .55, 1.05, 1.15, .16, 6))}
    ; (Her tail is a stub, lost in her coat.)
    ${fur(FLUFF.leg, 'dark', ball(0, .02, -.83, .06, 4))}
    ; (A foot is on the ground for longer than it is in the air: phase is her step, held back there.)
    ; Her hind legs: each comes down a quarter of a step before the front leg of its own side.
    (repeat 2 side
      (let beat (+ stride (* pi side) 1.5))
      (let phase (+ beat (* .45 (cos beat))))
      (let up (* go (max 0 (cos phase))))
      (let thigh (+ -.42 (* .48 go (sin phase))))
      (let shin (+ .92 (* .55 up)))
      (let hock (- -.6 (* .3 up)))
      ${hindLeg('(- (* side .42) .21)', -.12, -.5, 'thigh', 'shin', 'hock')}))))`,
  // (Her head is not rolled with her shoulders: it is one joint too many, and a bear's head stays level as she walks.)
  `; Raxbear's head, on her feet\n${LETS}\n${STAND_LETS}\n(move 0 ${RISE} 0
  (rotate x bend
    ${headAt(0, `(- -.07 (* .1 temper))`, 1.08, '(+ .2 (* .12 calm) (* .3 temper) (* -.12 lope))')}))`,
  `; Raxbear's forequarters, on her feet\n${LETS}\n${STAND_LETS}\n${UP}
  (rotate x bend
    ${fur(FLUFF.body, 'trunk', egg(0, -.05, .4, 1.04, 1.12, 1.02, .335))}
    ; The hump over her shoulders, and the thick neck that carries her head low.
    ; (The hump is fat and muscle over her shoulder blades, and shakes.)
    (move 0 (* .05 sag) 0 (rotate z (* .4 sway)
      ${fur(FLUFF.hump, 'tip', egg(0, .27, .3, 1.2, .8, 1.3, .2))}))
    ${fur(FLUFF.hump, 'tip', egg(0, .06, .74, 1.05, 1.05, 1.35, .22, 6))}
    ; The dewlap under her neck and the hide of her chest, hanging between her front legs.
    ${slack(0, -.1, .62, '(* 1.2 sway)', '(* 1.3 swing)', 'tip', egg(0, -.15, 0, .95, 1, 1.25, .17, 6))}
    ${slack(0, '(- -.22 drop)', .36, 'sway', 'swing', 'dark', egg(0, -.12, 0, 1.05, .7, 1.2, .2, 6))}
    ; Her front legs step in turn, and one of them is a paw when she swats.
    (repeat 2 side
      (let beat (+ stride (* pi side)))
      (let phase (+ beat (* .45 (cos beat))))
      (let up (* go (max 0 (cos phase))))
      (let paw (* hurt side (abs (sin (* 9 time)))))
      (let arm (- (+ .1 (* .5 go (sin phase))) (* 1.5 paw)))
      (let fore (- -.2 (+ (* .65 up) (* .5 paw))))
      ${frontLeg('(- (* side .42) .21)', -.15, .44, 'arm', 'fore')}))))`,
];

// 🪑 Sitting, as a bear does: down on her haunches with her back upright, her hind feet out in front of her, and
// her front paws on the ground between them.
const SIT_LETS = '(let breath (* .008 (sin (* 1.4 time))))\n(let settle (* .02 (sin (* 1.4 time))))';
const SIT = [
  `; Raxbear, sitting\n${LETS}\n${SIT_LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${fur(FLUFF.body, 'trunk', egg(0, .36, -.2, 1.12, .95, 1.1, .38), `(move 0 (+ .68 breath) -.06 (scale 1 1.2 .98 (orb 0 0 0 .34 8)))`)}
  ${fur(FLUFF.leg, 'dark', ball(0, .2, -.6, .06, 4))}
  ; Sat down, her belly lies in her lap and her hide settles round her haunches, and both rise as she breathes.
  ${slack(0, '(+ .36 breath (* .05 sag))', .16, 'sway', '(+ settle (- surge 1))', 'dark', egg(0, -.1, 0, 1.2, .78, 1.05, .28))}
  ${slack(0, .2, -.26, 0, '(* -1 settle)', 'trunk', egg(0, -.06, 0, 1.5, .5, 1.25, .28, 6))}
  ; Her hind legs, folded: the thigh along the ground and the foot turned up in front.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (move (* .3 s) .32 -.08
      (rotate y (* .42 s)
        ${hindLeg(0, 0, 0, -1.5, .35, -.3)})))
  )`,
  `; Raxbear's head, sitting\n${LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${headAt(0, `(- 1.28 (* .08 temper))`, .36, '(+ .12 (* .14 calm) (* .25 temper))')})`,
  `; Raxbear's forequarters, sitting\n${LETS}\n${SIT_LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${fur(FLUFF.hump, 'tip', egg(0, 1.0, -.1, 1.12, .9, 1.05, .25), egg(0, 1.12, .12, 1, 1.1, 1.05, .2, 6))}
  ; Her dewlap, down her chest.
  ${slack(0, '(+ 1.0 breath)', .2, 'sway', '(+ settle (- surge 1))', 'tip', egg(0, -.16, 0, 1, 1.15, .8, .2, 6))}
  (repeat 2 side
    (let paw (* hurt side (abs (sin (* 9 time)))))
    (let arm (- -.28 (* 1.4 paw)))
    (let fore (- .2 (* .6 paw)))
    ${frontLeg('(- (* side .44) .22)', .9, .1, 'arm', 'fore')}))`,
];

// 💤 Lying: flat on her belly with her hind legs out behind her and her chin on her front paws, asleep. Her
// back rises as she breathes.
const LOAF_LETS = '(let blink 1)\n(let breath (* .014 (sin (* 1.1 time))))';
const LOAF = [
  `; Raxbear, lying\n${LETS}\n${LOAF_LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${fur(FLUFF.body, 'trunk', `(move 0 (+ .3 breath) -.02 (scale 1.18 .82 1.45 (orb 0 0 0 .36 8)))`, egg(0, .3, -.5, 1.2, .86, 1.05, .34))}
  ${fur(FLUFF.leg, 'dark', ball(0, .34, -.88, .06, 4))}
  ; Lying, her hide spreads out on the ground either side of her, and rises a little as she breathes.
  ${fur(FLUFF.hang, 'trunk', `(move 0 (+ .13 (* .5 breath)) -.1 (scale 1.62 .42 1.5 (orb 0 0 0 .33 8)))`)}
  ; Her hind feet, out to each side of her rump.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (move (* .36 s) .15 -.5
      (rotate y (* -.5 s)
        ${fur(FLUFF.leg, 'dark', rod(0, 0, -.3, .2), `(move 0 -.05 -.4 (scale 1.1 .5 1.7 (orb 0 0 0 .09 6)))`)}))))`,
  `; Raxbear's head, lying\n${LETS}\n${LOAF_LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${headAt(0, `(+ .25 (* .3 breath))`, .92, '(+ .1 (* .06 calm))')})`,
  `; Raxbear's forequarters, lying\n${LETS}\n${LOAF_LETS}\n(move 0 ${RAXBEAR_LIFT} 0
  ${fur(FLUFF.body, 'trunk', egg(0, .32, .4, 1.12, .9, 1, .33))}
  ${fur(FLUFF.hump, 'tip', `(move 0 (+ .5 breath) .34 (scale 1.2 .7 1.3 (orb 0 0 0 .2 8)))`, egg(0, .36, .68, 1.05, .9, 1.2, .2, 6))}
  ; Her forearms, laid out in front of her, with her chin on them.
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (move (* .2 s) .1 .62
      (rotate y (* -.16 s)
        (rotate x (* -1.2 hurt side (abs (sin (* 9 time))))
          ${fur(FLUFF.leg, 'dark', rod(0, 0, .42, .18))}
          ${fur(FLUFF.foot, 'dark', `(move 0 -.03 .5 (scale 1.15 .52 1.4 (orb 0 0 0 .09 6)))`)}
          ${CLAW}
          (repeat 4 toe
            (let tx (- (* .046 toe) .069))
            (capsule tx -.045 .6 tx -.07 .68 .02 3)))))))`,
];

// 🤸 Thrown (raxbear.mjs MOOD.tumble): nothing in her is held. The page turns her end over end about her middle, which is RAXBEAR_MIDDLE up, and lays
// her on her side when she stops (view.mjs); here every leg and her neck swing late. The creature states say how she is flying:
//   speed   how hard her limbs are thrown about, 0 … 1     look  how far they trail behind her (a spring)
//   temper  0 in the air … 1 flat out: her eyes shut, till she opens her mouth
export const RAXBEAR_MIDDLE = RAXBEAR_LIFT + 2; // (high enough that no swing of a limb could carry it under the ground)
// How far over the ground her middle is as she lies on her side, in the air and flat out.
export const RAXBEAR_FLAT = Object.freeze({ air: .5, down: .36 });
const RAG_LETS = `(let wild (min 1 speed))
(let calm 0) (let blink (* temper (- 1 voice))) (let snarl (* .4 wild)) (let ear-l (* .6 look)) (let ear-r (* -.5 look))`;
const flail = (rate, phase, size) => `(* ${size} wild (sin (+ ${phase} (* ${rate} time))))`;
const LIMP = [
  `; Raxbear, thrown\n${RAG_LETS}\n(move 0 ${RAXBEAR_MIDDLE} 0
  ${fur(FLUFF.body, 'trunk', egg(0, -.06, -.02, 1, 1.02, 1.42, .36))}
  ; (Thrown, her belly is thrown about too.)
  ${slack(0, -.2, -.04, flail(7, .4, .5), `(+ (* .7 look) ${flail(9, 2, .4)})`, 'dark', egg(0, -.16, 0, 1.02, .66, 1.55, .27))}
  (rotate x (+ (* -.3 look) ${flail(6, 1.6, .2)})
    ${fur(FLUFF.body, 'trunk', egg(0, -.02, -.46, 1, 1, 1.12, .35))}
    (repeat 2 side
      (let thigh (+ (* .9 wild) (* .8 look) (* .9 wild (sin (+ 1.3 (* 2.7 side) (* 9 time))))))
      (let shin (+ .5 (* .5 look) (* .6 wild (sin (+ (* 2 side) (* 11 time))))))
      (let hock (+ -.4 (* .5 wild (sin (+ 2 side (* 13 time))))))
      ${hindLeg('(- (* side .5) .25)', -.12, -.5, 'thigh', 'shin', 'hock')})))`,
  `; Raxbear's head, thrown\n${RAG_LETS}\n(move 0 ${RAXBEAR_MIDDLE - .06} 1.06
  (rotate x (+ (* .6 look) ${flail(8, .7, .4)})
    (scale ${HEAD_SIZE} ${HEAD_SIZE} ${HEAD_SIZE}
      ${HEAD})))`,
  `; Raxbear's forequarters, thrown\n${RAG_LETS}\n(move 0 ${RAXBEAR_MIDDLE} 0
  (rotate x (+ (* .3 look) ${flail(6, 0, .2)})
    ${fur(FLUFF.body, 'trunk', egg(0, -.03, .42, 1, 1.12, 1.02, .345))}
    ${fur(FLUFF.hump, 'tip', egg(0, .23, .36, 1.15, .78, 1.35, .2), egg(0, .1, .72, 1.02, 1.02, 1.3, .21, 6))}
    (repeat 2 side
      (let arm (+ (* -1.2 wild) (* -.9 look) (* 1 wild (sin (+ (* 2.4 side) (* 10 time))))))
      (let fore (+ -.5 (* .7 look) (* .7 wild (sin (+ 1 (* 2 side) (* 12 time))))))
      ${frontLeg('(- (* side .5) .25)', -.15, .44, 'arm', 'fore')})))`,
];

// Her bodies by raxbear.mjs POSE: each a trunk, a head and her forequarters.
export const RAXBEAR_BODIES = Object.freeze([LOAF, SIT, STAND, LIMP].map(Object.freeze));
