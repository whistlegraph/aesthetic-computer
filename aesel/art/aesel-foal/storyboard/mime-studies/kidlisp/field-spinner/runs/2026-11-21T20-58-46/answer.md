```lisp
fade:indigo-blue-black
(ink 170 255 0)
(line 0 127 64 64)
(line 64 64 127 0)
(ink 180 90 255)
(line 0 96 96 0)
(line 20 127 127 30)
(ink 170 255 0)
(circle 92 38 2)
(ink 180 90 255)
(circle 34 84 2)
(ink 200 255 80)
(circle 104 100 1)
(spin 2.4)
(zoom 1.04)
```

I kept the seed's structure, with strands first, beads next, then spin and zoom. Every coordinate is a literal integer from 0 to 127, so nothing like `h-8` is left. The three beads sit off-centre at (92, 38), (34, 84) and (104, 100). The lime and violet strands are bright against the indigo-to-black fade.