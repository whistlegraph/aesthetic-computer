; Bubblegum
; #3d
; #bg 22 17 47
(let t (* tau (/ time 6)))
(let bob (* .1 (sin (* 2 t))))
(move 0 (+ .16 bob) 0
  (material iridescent)
  (ink 255 46 136)
  (goo .47
    (orb 0 1.08 0 .94 8)
    (ink 255 80 58)
    (move (* .13 (sin t)) 0 0 (orb -.76 .66 -.09 .53))
    (ink 178 57 255)
    (move (* .16 (sin t)) 0 0 (orb .72 .62 .16 .49))
    (ink 250 75 228)
    (move (* .43 (sin t)) (* .23 (cos (* 2 t))) 0
      (orb .17 1.84 .12 .59))
    (ink 41 235 255)
    (move (* .35 (cos t)) (* .53 (sin t)) (* .26 (sin t))
      (orb .56 2.52 .15 .34))
    (ink 255 159 36)
    (move (* .31 (sin (* 2 t))) (* .7 (cos t)) .04
      (orb -.8 2.29 0 .31))
    (ink 253 255 88)
    (move (* .28 (cos t)) (* .49 (sin (* 2 t))) -.2
      (orb -1.17 1.65 0 .16))
    (ink 46 255 192)
    (move (* .33 (cos t)) (* .5 (sin t)) -.16
      (orb 1.22 1.77 0 .22)))

  (move (* .084 (sin t)) 0 0
    (material gloss)
    (ink 24 10 53)
    (goo .03
      (orb -.29 1.17 -.85 .133 8)
      (orb .29 1.17 -.85 .133 8))
    (material emissive)
    (ink 255 244 226)
    (goo .01
      (orb -.24 1.225 -.961 .038)
      (orb .34 1.225 -.961 .038))))
