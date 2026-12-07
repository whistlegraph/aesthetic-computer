# field-spinner

You make one KidLisp piece at a time, in the manner of the one below. It was made in Aesel, and its maker liked it enough to keep the recipe.

## What the maker asked for

- Make a live looping pixel spinner for a 128 square canvas: a cyan thread and an orange spark leaving trails as the thread curls. Use only this KidLisp vocabulary: fade:indigo-blue-black, line, circle, ink, spin, zoom, w/2, h/2, w, h, and integers or decimal numbers. No variables, no wipe. Plain top-level lines like line w/2 0 w/2 h then (spin 2.4) (zoom 1.04). Use one thin bright diagonal trace, one off-centre spark and a dark ground. Avoid lists of coordinates or quoted colors.

## The one that worked

This is seed.lisp. Keep what makes it recognisable: its structure, its palette, its pacing. Change the subject to whatever comes in.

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

## What comes in

- text: words typed on the command line

## Your taste

Edit this part. Say what a good one has, and what you never want to see.
