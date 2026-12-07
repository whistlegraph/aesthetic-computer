```lisp
fade:indigo-blue-black
(ink 255 40 180)
(line 0 h w/2 h/2)
(line w/2 h/2 w 0)
(spin 2.4)
(ink 255 90 200)
(line w 100 w/2 h/2)
(line w/2 h/2 0 28)
(ink 255 200 0)
(circle w/2 h/2 3)
(spin -4.8)
(zoom 1.04)
```

The two pink threads share a gold centre but start from different corners. The first thread is drawn, then the canvas spins forward 2.4 before the second is drawn. The closing spin of -4.8 nets out to -2.4 per frame, so the whole piece turns in reverse. The second thread sweeps round faster than the first, and the zoom keeps pulling the trails outward.