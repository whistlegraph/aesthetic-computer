; Hermit
; #3d
; #bg 219 222 255
; Each unit is 2.5 cm. The screen faces the first seat.
(scale .025
  (let scuttle (* 5 time))
  (let bounce (* 1.4 (sin scuttle)))

  ; Two pairs of walking legs. Each foot stays down for half a stride.
  (repeat 2 side
    (rotate y (* side pi)
      (repeat 2 pair
        (let phase (+ scuttle (* pi (+ side pair))))
        (rotate y (- .53 (* pair 1.25))
          (move 24 24 0
            (rotate z (* .18 (max 0 (sin phase)))
              (ink 255 115 55)
              (scale 2 (capsule 0 0 0 16.5 4.5 0 5.5 5))
              (ink 235 52 42)
              (move 31 10 0 (rotate z .54 (slab -4.5 -36.943 -4 4.5 1 4)))))))))

  (move 0 bounce 0
    ; Cabinet, tube, handle and rear vents.
    (ink 255 240 207)
    (slab -43 39 -19 43 108 16)
    (material iridescent)
    (ink 169 115 216)
    (slab -35 45 16 35 99 53)
    (material plain)
    (ink 92 76 93)
    (move 0 73 53.5 (scale 3 5 1 (text "IIIIIII" 3.4)))
    (slab -10 51 53 10 58 54)
    (material gloss)
    (ink 253 225 187)
    (repeat 2 side
      (move (- (* 34 side) 17) 0 0 (slab -2 108 -4 2 120 4)))
    (slab -19 118 -4 19 123 4)

    ; A pink heart between two mint parentheses.
    (ink 23 30 55)
    (patch 6
      -36 101 -19.5   -12 101 -19.5    12 101 -19.5   36 101 -19.5
      -36  85 -19.5   -12  85 -23.5    12  85 -23.5   36  85 -19.5
      -36  68 -19.5   -12  68 -23.5    12  68 -23.5   36  68 -19.5
      -36  52 -19.5   -12  52 -19.5    12  52 -19.5   36  52 -19.5)
    (material emissive)
    (move 0 74 -22
      (repeat 2 side
        (let sign (- (* side 2) 1))
        (ink 130 255 215)
        (move (* 24 sign) -12 0
          (rotate y (* side pi) (scale 5.58 9 1 (text "C" 3))))
        (ink 255 85 142)
        (rotate z (* sign .785398) (slab -7 -8 -1 7 14 0))))

    (material plain)
    (ink 255 84 41)
    (slab -36 17 -40 36 41 32)
    (ink 57 22 50)
    (move 0 25 -40.4 (scale 3.6 2 1 (text "U" 4)))
    (repeat 2 side
      (let sign (- 1 (* 2 side)))
      (material gloss)
      (move (* 17 sign) 48 -36
        (ink 32 23 52) (scale 1.7 (orb 0 0 0 6 6))
        (ink 255 251 219) (slab -5 0 -9.3 -.5 4.5 -6))

      ; The two pincers snap in alternation.
      (let snap (sin (+ scuttle (* side pi))))
      (move (* 44 sign) (+ 27 (* 2 snap)) -45
        (scale (+ .9 (* side .2))
          (ink 246 56 28)
          (scale 3 2.8 2.55 (orb 0 0 0 6 6))
          (repeat 2 finger
            (let jaw (- (* finger 2) 1))
            (move (* jaw 10) 10 0
              (rotate z (* jaw (+ .01 (* .35 snap)))
                (ink 255 132 53)
                (move 0 9 0 (scale 1.32 2.65 1.4 (orb 0 0 0 6 4)))))))))))
