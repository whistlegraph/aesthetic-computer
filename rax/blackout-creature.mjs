// Editable KidLisp objects for Blackout. Print either source and open it
// in Raxbox to model a single part. Distances inside the scale are cm.
// The shared object compiler admits the same bounded programs in both hosts.
const colors={
  walker:  {skin:'199 191 152', iris:'255 217 110', gape:.21, brow:.16},
  runner:  {skin:'199 157 134', iris:'255 91 46',   gape:.33, brow:.32},
  brute:   {skin:'157 174 166', iris:'255 158 62',  gape:.16, brow:.25},
  spitter: {skin:'160 192 118', iris:'223 255 97',  gape:.40, brow:.12},
};

// The hinge is open at pi. The game samples the same motion as the
// standalone object, advancing it by attack progress instead of wall time.
export function blackoutHeadSource(kind) {
  const {skin,iris,gape,brow}=colors[kind];
  return `; Blackout skull
; #3d
; #bg 25 28 32
(move 0 .25 0 (scale .01
  (def gape ${gape})
  (def brow ${brow})
  (let bite (+ .055 (* gape (- 1 (cos time)))))
  (fade 69 41 48 ${skin})
  (move 0 3 -2 (scale 2.34 2.66 2.32 (orb 0 0 0 5 8)))
  (repeat 2 side
    (let s (- (* 2 side) 1))
    (move (* s 5) (* s .36) 8
      (rotate z (* s brow)
        (fade 49 21 22 13 12 19)
        (scale 1.03 .76 .55 (orb 0 0 0 4.15 8))
        (ink ${skin})
        (capsule -3.8 2.8 1.5 3.6 3 .8 2.05 6)
        (material emissive)
        (ink ${iris})
        (move 0 -.18 2.13 (scale 1 .9 .8 (orb 0 0 0 1.39 6)))))
    (fade 91 43 46 ${skin})
    (capsule (* s 9.4) -2 6 (* s 5.8) -5.5 9 3.4 5)
    (ink 83 28 29)
    (tri (* s 1.7) -2 9.5 (* s 6.4) -4.7 10.4 (* s 3.6) -6 10.1)
    (ink 104 58 55)
    (move (* s 11) -1.3 -1.1 (scale .58 1.55 .8 (orb 0 0 0 2.4 5))))

  ; Forehead rising from the sockets, a ridge above the left eye
  (fade 113 91 74 ${skin})
  (patch 4
    -9 5 6   -2 2.3 11   3 1.8 11   9 4 6
    -9 9 6   -3 8 11     4 8 11     8 9 6
    -6 13 4  -2 12 9     2 12 9     6 13 4
    -4 15 0  -1 16 3     1 16 3     4 15 0)
  ; Bridge and broken nose
  (fade 100 50 46 ${skin})
  (tri 0 3 10.4 -2.5 -4.5 9.8 0 -4 13.9)
  (tri 0 3 10.4 0 -4 13.9 2.5 -4.5 9.8)
  (ink 39 15 23)
  (tri 0 -2 13.2 -2 -5 11 2.5 -5 11)

  ; Exposed gums, one broken canine
  (fade 12 6 13 80 11 25)
  (move 0 -8.5 5 (scale 1.48 1.62 1.16 (orb 0 0 0 4.4 6)))
  (ink 137 30 37)
  (capsule -5.4 -5.5 9.8 5.5 -5.5 9.8 2.2 5)
  (fade 154 101 74 255 236 188)
  (repeat 5 i
    (move (- (* 2 i) 4) 0 11.1
      (quad -.95 -5.6 0 -.63 (- -7.2 (* .85 (cos i))) .5 .69 (- -7 (* .75 (sin i))) .3 .8 -5.6 0)))

  ; Broken mandible, hinged behind the cheeks
  (move .4 -4 0
    (rotate x bite
      (fade 79 23 27 160 93 69)
      (repeat 2 side
        (let s (- (* 2 side) 1))
        (capsule (* 8.4 s) 1 2 (* 5 s) -6.2 8.4 3.8 5))
      (fade 69 20 30 171 98 83)
      (patch 4
        -5.1 -7.1 8   -3 -9.7 12   3 -9.7 12    5.1 -7 8
        -6.9 -6.7 9   -4 -7.2 13   4 -7.2 13    6.6 -6 9
        -6.5 -5.3 8   -3 -5.1 13   3 -5.3 13    6.4 -5.2 8
        -5.4 -4.6 7   -4 -4.8 11   4 -4.8 11    5.2 -4.5 7)
      (fade 126 71 58 228 216 176)
      (repeat 4 i
        (move (- (* 2.2 i) 3.3) 0 9.9
          (quad -1.1 -5 0 .75 -5 0 .3 (+ -3.7 (* .7 (sin i))) .2 -.61 -3.9 .1)))))))`;
}

// An open chest. Two bicubic surfaces curve back into the coat. The ribs
// slope toward the sternum, with the right side torn away at the bottom.
export function blackoutChestSource(kind) {
  const spitter=kind==='spitter';
  return `; Blackout chest
; #3d
; #bg 25 28 32
(scale .01
  (def space 3.8)
  (def length 6.9)
  (fade 54 10 20 168 39 47)
  (patch 5
    -5 19 13   -1 15 15    5 17 15    6 22 11
    -8 22 14   -4 26 18    6 19 18    8 24 14
    -8 41 11   -2 33 20    6 45 17   10 39 11
    -6 43 11   -2 48 18    2 45 18    7 47 11)
  (material gloss)
  (fade 42 6 13 ${spitter ? '144 192 31' : '111 11 27'})
  (move -1.1 34 15 (scale 1.35 2.16 .6 (orb 0 0 0 4 6)))
  (material plain)
  (repeat 2 side
    (let s (- 1 (* side 2)))
    (repeat 4 rib
      (let reach (* s (+ length (* 1.7 (sin rib)))))
      (move 0 (+ 28 (* space rib) (* s .8)) 0
        (fade 122 59 44 244 204 145)
        (capsule reach .9 12.5 (* reach .62) .25 17.5 1.5 4)
        (capsule (* reach .62) .25 17.5 (* s 1.4) -1 18.2 1.38 4))))
  (ink 114 15 28)
  (tri -6.2 30 16 -4.1 29 16 -6 12 18)
  (tri 3 28 16 1 26 17 2.8 18 18)
  (fade 110 28 31 227 209 147)
  (patch 3
    -2 30 17   -1 29 20   1 30 20   1 31 17
    -2 33 17   -2 33 19   1 34 19   2 36 18
    -1 39 18   -2 40 20   1 40 20   1 41 18
    -3 41 17   -1 43 20   1 43 20   2 42 17))`;
}
