// 🐈 Raxcat's three bodies, in KidLisp: lying, sitting and on her feet
// (raxcat.mjs POSE). Her coat is a running piece worn as a living skin, so her
// stripes never hold still (RAXCAT_COAT). Each body reads what she is doing through the
// creature states (object-language.mjs BODY_STATES), as the page keeps them:
//   speed     metres a second: her legs and how her tail is carried
//   distance  metres walked: the step she is on, so a still cat has still legs
//   hit       seconds since a hand left her: 0 while she purrs
//   hurt      1 while she swats: ears flat, a paw up
// She faces +z and stands on y = 0.
// 🧶 Her coat is a piece of her own: four lines a frame thrown across white,
// black, grey or white again, and gone soft, so the ginger shows through with
// markings that drift. (Chosen by eye from six in the real view: the darker
// ones made a brown cat.) It is kept here so that she is marked with no
// network (texture-loaders.mjs).
export const RAXCAT_COAT = Object.freeze({ code: 'raxcat', source: 'white, ink (? black gray white white), line, line, line, line, blur 2' });
const COAT = `(material $${RAXCAT_COAT.code}) (ink 255 172 78)`;
const CREAM = '(material plain) (ink 255 236 214)';
const PURR = '(let purr (max 0 (- 1 (* .5 hit))))';
// 🫧 She is made of round things (2026-12-22, @jeffrey: "more furry and less
// boxy … soft and fluffffy"): balls, balls pulled long, and rods, inside the
// dialect's 512 triangles a body. `(fur length …)` round a part says how long
// her fur is there, and the page grows it in soft shells (fur.mjs): long on
// her body and tail, short on her face so her eyes are not lost in it.
const ball = (x, y, z, r, sides = 8) => `(orb ${x} ${y} ${z} ${r} ${sides})`;
const egg = (x, y, z, sx, sy, sz, r, sides = 8) => `(move ${x} ${y} ${z} (scale ${sx} ${sy} ${sz} (orb 0 0 0 ${r} ${sides})))`;
const fur = (length, ...forms) => `(fur ${length} ${COAT} ${forms.join('\n  ')})`;
const FLUFF = { body: .075, tail: .08, leg: .034, face: .024, cheek: .055, ear: .014 };
// Her head about its own middle: skull, cheeks, ears that go flat, muzzle, nose.
// `open`: her eyes are open and lit, or the dark lines of a cat asleep.
const head = (open) => `
  ${fur(FLUFF.face, egg(0, 0, 0, 1, .92, 1, .095))}
  ${fur(FLUFF.cheek, ball(-.06, -.036, .02, .054, 4), ball(.06, -.036, .02, .054, 4))}
  (repeat 2 side
    (move (- (* side .116) .058) .07 -.012
      (rotate x (* -1.2 hurt)
        ${fur(FLUFF.ear, '(scale .95 1.7 .5 (orb 0 .022 0 .034 4))')})))
  ${CREAM}
  ${egg(0, -.036, .092, 1.25, .8, 1, .042, 6)}
  (ink 255 118 160)
  ${ball(0, -.018, .134, .014, 4)}
  ${open ? `(material emissive) (ink 150 255 190)
  ${ball(-.043, .022, .086, .026, 6)}
  ${ball(.043, .022, .086, .026, 6)}
  (material plain) (ink 24 16 20)
  ${egg(-.044, .022, .107, .55, 1.25, .5, .014, 4)}
  ${egg(.044, .022, .107, .55, 1.25, .5, .014, 4)}` : `(ink 46 26 22)
  ${egg(-.044, .02, .106, 1.8, .28, .5, .016, 4)}
  ${egg(.044, .02, .106, 1.8, .28, .5, .016, 4)}`}`;
// She rubs her head from side to side under a hand.
const nuzzle = (x, y, z, open) => `
  (move ${x} ${y} ${z}
    (rotate z (* .32 purr (sin (* 5 time)))
      ${head(open)}))`;
// A tail from its root, along -z before it is turned, with a soft end.
const tail = (length) => fur(FLUFF.tail, `(capsule 0 0 0 0 0 ${-length} .078 8)`, ball(0, 0, -length, .042, 6));

export const RAXCAT_LOAF = `; Raxcat, lying
${PURR}
(move (* .004 purr (sin (* 70 time))) (+ .008 (* .006 (sin (* 1.8 time)))) 0
  ${fur(FLUFF.body, egg(0, .115, -.04, 1.15, .88, 2.05, .13), ball(0, .125, .17, .11), ball(-.085, .09, -.17, .088, 6), ball(.085, .09, -.17, .088, 6))}
  ; Her tail lies along her side, and the end of it twitches in her sleep.
  (move .13 .045 -.26
    (rotate y (+ 2.75 (* .28 (max 0 (sin (* .6 time))) (sin (* 7 time))))
      ${tail(.38)}))
  ${CREAM}
  ${egg(-.062, .03, .31, 1, .72, 1.5, .038, 6)}
  (move .062 .03 .29
    (rotate x (* -1.3 hurt (abs (sin (* 18 time))))
      ${egg(0, 0, .02, 1, .72, 1.5, .038, 6)}))
  ${nuzzle(0, .21, .34, false)})`;

export const RAXCAT_SIT = `; Raxcat, sitting
${PURR}
(move (* .004 purr (sin (* 70 time))) .008 0
  ${fur(FLUFF.body, egg(0, .115, -.1, 1.15, .92, 1.25, .125), egg(0, .27, .0, 1, 1.5, 1, .105), ball(0, .33, .07, .09))}
  ; Her tail is round her on the floor.
  (move 0 .045 -.2
    (rotate y (+ 1.95 (* .22 (sin (* 1.1 time))))
      ${tail(.4)}))
  ${fur(FLUFF.leg, '(capsule -.062 .3 .11 -.062 .03 .14 .075 8)')}
  ${CREAM}
  ${egg(-.062, .028, .16, 1, .65, 1.35, .042, 6)}
  ; The paw she swats with.
  (move .062 .3 .11
    (rotate x (* -2.1 hurt (abs (sin (* 18 time))))
      ${fur(FLUFF.leg, '(capsule 0 0 0 0 -.27 .03 .075 8)')}
      ${CREAM}
      ${egg(0, -.272, .05, 1, .65, 1.35, .042, 6)}))
  ${nuzzle(0, .51, .14, true)})`;

export const RAXCAT_STAND = `; Raxcat, on her feet
${PURR}
(let stride (* 9 distance))
(let go (min 1 (* 2 speed)))
(let lope (min 1 (/ speed 6)))
(move 0 (+ .008 (* .02 go (abs (sin stride)))) 0
  ${fur(FLUFF.body, egg(0, .31, -.03, 1, 1, 2.3, .115), ball(0, .32, .19, .108, 6), ball(0, .32, -.21, .115, 6), ball(0, .39, .3, .082, 6))}
  ; Four legs, the diagonal pairs in step, and one of them a paw when she swats.
  (repeat 2 side
    (repeat 2 end
      (let phase (+ stride (* pi (+ side end))))
      (move (- (* side .15) .075) .26 (- (* end .42) .21)
        (rotate x (- (* .6 go (sin phase)) (* 1.4 hurt side end (abs (sin (* 18 time)))))
          ${fur(FLUFF.leg, '(capsule 0 0 0 0 -.225 0 .075 6)')}
          ${CREAM}
          ${egg(0, -.232, .016, 1, .65, 1.35, .042, 6)}))))
  ; Her tail is up when she walks and streams out behind her when she runs.
  (move 0 .38 -.3
    (rotate y (* .35 (sin (* 1.3 time)))
      (rotate x (- 1.25 (* 1.05 lope))
        ${tail(.42)})))
  ${nuzzle(0, .48, .4, true)})`;

export const RAXCAT_BODIES = Object.freeze([RAXCAT_LOAF, RAXCAT_SIT, RAXCAT_STAND]);
