; Berz Tiger
; #3d
; #bg 16 24 20
; A cat whose coat is a running piece. $berz draws black and white lines and
; the orange ink shows through the white, so the stripes never hold still.
; One picture runs across the body, the neck, the head, the legs and the tail.
(let stride (* 5 time))
(move 0 (* .03 (sin (* 2 stride))) 0
  (material $berz)
  (ink 255 170 70)
  (slab -.32 .62 -.85 .32 1.12 .75)
  (slab -.24 .82 .75 .24 1.22 1.05)
  (move 0 (* .02 (sin stride)) 0
    (slab -.3 .9 1 .3 1.42 1.5)
    (slab -.28 1.42 1.08 -.12 1.58 1.2)
    (slab .12 1.42 1.08 .28 1.58 1.2))

  ; Four legs, the diagonal pairs in step.
  (repeat 2 side
    (repeat 2 end
      (let phase (+ stride (* pi (+ side end))))
      (move (- (* side .5) .25) .66 (- (* end 1.2) .6)
        (rotate x (* .45 (sin phase))
          (slab -.11 -.66 -.11 .11 0 .11)))))

  (move 0 1.02 -.85
    (rotate y (* .5 (sin (* .7 stride)))
      (rotate x -.6 (capsule 0 0 0 0 0 -.8 .07 6))))

  (move 0 (* .02 (sin stride)) 0
    (material emissive)
    (ink 120 255 190)
    (orb -.14 1.24 1.5 .05 6)
    (orb .14 1.24 1.5 .05 6)
    (material plain)
    (ink 30 20 24)
    (slab -.06 1.04 1.5 .06 1.1 1.54)))
