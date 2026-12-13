; The bass player's index finger touches the string at exposure zero.
wipe 255 0 255
; Body and bent boots.
ink 20 26 41
tri 52 89 58 129 40 132
tri 60 91 72 122 64 136
box 35 128 17 5
box 60 132 18 5
ink 167 97 138
tri 43 61 39 99 77 100
tri 43 61 72 101 63 59
; Head in a tall cap.
ink 244 185 115
circle 52 48 12
tri 61 45 69 52 60 53
ink 26 30 44
box 57 44 3 3
ink 105 172 164
tri 34 43 45 18 58 38
tri 35 43 58 37 66 42
ink 231 147 109
circle 46 21 4
; Upright bass. Long neck, two bouts, f-holes, endpin.
ink 19 24 39
box 102 122 3 15
ink 227 143 85
circle 101 82 14
circle 102 105 21
tri 86 106 103 76 119 106
ink 166 82 71
circle 101 104 16
ink 236 175 113
box 99 32 7 62
circle 103 31 6
ink 39 44 55
box 101 38 3 64
line 92 96 89 105
line 113 96 110 105
ink 251 207 140
line 102 39 102 112
box 97 110 11 2
; Left hand holds the neck. Right hand pulls away from the vibrating string.
ink 190 115 146
tri 52 62 64 70 98 55
ink 245 185 118
circle 99 55 3
ink 213 138 153
tri 49 68 61 88 78 88
ink 246 189 127
line 71 86 (+ 91 (* 8 (cos (* f .523599)))) 83
line 71 87 (+ 91 (* 8 (cos (* f .523599)))) 84
circle (+ 91 (* 8 (cos (* f .523599)))) 83 3
