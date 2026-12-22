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
// Her head about its own middle: skull, ears that go flat, muzzle, nose.
// `eyes` are open and lit, or the dark lines of a cat asleep.
const head = (open) => `
  ${COAT}
  (slab -.085 -.07 -.075 .085 .07 .09)
  (repeat 2 side
    (move (- (* side .11) .055) .068 -.01
      (rotate x (* -1.2 hurt)
        (slab -.03 0 -.022 .03 .062 .022))))
  ${CREAM}
  (slab -.046 -.062 .088 .046 -.004 .122)
  (ink 255 118 160)
  (slab -.014 -.012 .12 .014 .004 .13)
  ${open ? `(material emissive) (ink 150 255 190)
  (orb -.042 .022 .088 .017 6)
  (orb .042 .022 .088 .017 6)
  (material plain) (ink 24 16 20)
  (slab -.046 .008 .1 -.038 .036 .107)
  (slab .038 .008 .1 .046 .036 .107)` : `(ink 46 26 22)
  (slab -.062 .016 .088 -.022 .024 .094)
  (slab .022 .016 .088 .062 .024 .094)`}`;
// She rubs her head from side to side under a hand.
const nuzzle = (x, y, z, open) => `
  (move ${x} ${y} ${z}
    (rotate z (* .32 purr (sin (* 5 time)))
      ${head(open)}))`;

export const RAXCAT_LOAF = `; Raxcat, lying
${PURR}
(move (* .004 purr (sin (* 70 time))) (+ .008 (* .006 (sin (* 1.8 time)))) 0
  ${COAT}
  (slab -.125 0 -.3 .125 .2 .22)
  (slab -.1 .06 .2 .1 .2 .3)
  ; Her tail lies along her side, and the end of it twitches in her sleep.
  (move .125 .034 -.26
    (rotate y (+ 2.75 (* .28 (max 0 (sin (* .6 time))) (sin (* 7 time))))
      (capsule 0 0 0 0 0 -.4 .03 6)))
  ${CREAM}
  (slab -.1 0 .22 -.03 .05 .36)
  (move .065 .025 .29
    (rotate x (* -1.3 hurt (abs (sin (* 18 time))))
      (slab -.035 -.025 -.07 .035 .025 .07)))
  ${nuzzle(0, .2, .36, false)})`;

export const RAXCAT_SIT = `; Raxcat, sitting
${PURR}
(move (* .004 purr (sin (* 70 time))) .008 0
  ${COAT}
  (slab -.13 0 -.24 .13 .21 .05)
  (slab -.1 .12 -.1 .1 .33 .1)
  (slab -.085 .26 .02 .085 .44 .16)
  ; Her tail is round her on the floor.
  (move 0 .034 -.22
    (rotate y (+ 1.95 (* .22 (sin (* 1.1 time))))
      (capsule 0 0 0 0 0 -.42 .03 6)))
  (slab -.095 0 .08 -.03 .3 .16)
  ; The paw she swats with.
  (move .0625 .3 .12
    (rotate x (* -2.1 hurt (abs (sin (* 18 time))))
      (slab -.0325 -.3 -.04 .0325 0 .04)))
  ${CREAM}
  (slab -.1 0 .1 -.025 .04 .2)
  ${nuzzle(0, .5, .2, true)})`;

export const RAXCAT_STAND = `; Raxcat, on her feet
${PURR}
(let stride (* 9 distance))
(let go (min 1 (* 2 speed)))
(let lope (min 1 (/ speed 6)))
(move 0 (+ .008 (* .02 go (abs (sin stride)))) 0
  ${COAT}
  (slab -.11 .22 -.3 .11 .4 .26)
  (slab -.085 .3 .22 .085 .43 .36)
  ; Four legs, the diagonal pairs in step, and one of them a paw when she swats.
  (repeat 2 side
    (repeat 2 end
      (let phase (+ stride (* pi (+ side end))))
      (move (- (* side .15) .075) .24 (- (* end .44) .22)
        (rotate x (- (* .6 go (sin phase)) (* 1.4 hurt side end (abs (sin (* 18 time)))))
          (slab -.038 -.24 -.04 .038 0 .04)))))
  ; Her tail is up when she walks and streams out behind her when she runs.
  (move 0 .37 -.3
    (rotate y (* .35 (sin (* 1.3 time)))
      (rotate x (- 1.25 (* 1.05 lope))
        (capsule 0 0 0 0 0 -.44 .03 6))))
  ${nuzzle(0, .44, .42, true)})`;

export const RAXCAT_BODIES = Object.freeze([RAXCAT_LOAF, RAXCAT_SIT, RAXCAT_STAND]);
