; A bird plays a bell with its beak. Frame zero is contact.
wipe 255 0 255
; Feet, tail, belly and folded wing.
ink 237 158 104
line 63 98 58 127
line 73 102 77 126
line 58 127 48 130
line 77 126 88 128
ink 62 156 155
tri 33 100 65 75 23 71
circle 65 87 24
ink 245 183 116
tri 49 88 75 107 83 72
ink 232 113 97
tri 43 81 71 78 48 104
ink 60 119 130
tri 46 84 65 82 49 97
; The neck leans forward through the stroke.
ink 64 166 162
tri 63 82 82 80 (+ 85 (* 5 (cos (* f .523599)))) (+ 54 (* 11 (cos (* f .523599))))
circle (+ 85 (* 5 (cos (* f .523599)))) (+ 54 (* 11 (cos (* f .523599)))) 12
ink 237 148 112
tri 75 (+ 49 (* 11 (cos (* f .523599)))) 67 (+ 36 (* 11 (cos (* f .523599)))) 86 (+ 48 (* 11 (cos (* f .523599))))
ink 243 195 125
tri (+ 91 (* 5 (cos (* f .523599)))) (+ 54 (* 11 (cos (* f .523599)))) (+ 108 (* 5 (cos (* f .523599)))) (+ 64 (* 11 (cos (* f .523599)))) (+ 91 (* 5 (cos (* f .523599)))) (+ 61 (* 11 (cos (* f .523599))))
ink 21 31 44
circle (+ 89 (* 5 (cos (* f .523599)))) (+ 52 (* 11 (cos (* f .523599)))) 2
; Bell lip, crown and stand.
ink 202 146 88
box 111 91 3 28
box 103 118 19 3
ink 247 195 119
circle 113 80 5
tri 113 77 100 92 126 92
ink 237 133 97
box 99 91 28 3
