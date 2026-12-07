```lisp
fade:indigo-blue-black
(ink 0 255 255)
(line 0 h w/2 h/2)
(line w/2 h/2 w 0)
(ink 255 140 0)
(circle 92 38 2)
(spin 2.4)
(zoom 1.04)
```

The cyan thread is the thin diagonal made from two `line` calls, and the orange spark is a small off-centre `circle`. Colours are given as integer RGB values, so there are no quoted names. `spin` and `zoom` carry everything outward and round each frame, which makes the thread curl.

Since `fade:indigo-blue-black` is the first line, it repaints the dark ground every frame. That may leave only faint trails. If you want longer ones, the ground would need to be drawn less often, but that needs vocabulary outside your list.