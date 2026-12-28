# AC Toons 01 · Fetch!

Pip goes after a stick drawn on notebook paper. Tap once to play. On the second
viewing, tap during the chase to call up to three more pups. Watch who brings
back the stick.

Open `Fetch.html` offline in a browser. Space pauses or resumes and R restarts.
To play it in Aesthetic Computer, drag `toons.mjs` into the AC window.

## Release

1. Put the built-in piece at `toons fetch` and check `aesthetic.computer/toons~fetch`
   on a phone after deployment. The short command `toons` currently plays the
   same episode. For a handle-scoped release, use `publish` after dragging in the
   piece and share the address AC returns.
2. Post `Fetch.gif` with the playable address. Try “A pencil draws a stick.
   Pip takes it from there. Tap again to call a friend.”
3. Use `Fetch.mp4` for the square cut and `Fetch - vertical.mp4` for a vertical
   short. Both run 17 seconds with stereo sound and show the untapped ending.
   `Fetch.png`, `Card.png` and `Icon.png` are the still, link card and avatar.

## Make another

Give one AC tool a personality, let it make one mark, then let Pip misunderstand
it. For a second short, an eraser could rub out Pip's shadow. A tap brings it
back a beat behind him.

The drawings, shots and sound cues live in
`system/public/aesthetic.computer/disks/toons.mjs`. Reuse the drawings like
Flash symbols. Change a face or a paw on its own pivot, hold each gallop pose
for two frames and time the impact to a single frame. Keep the gag inside the
640 × 640 square. The field extends to fit the screen.

`picture()` cuts between shots at 24 fps. `cues` places the AC voices on that
timeline. The standalone player and movie renderer use the same drawings and
print the voices with AC's sound-on-film tools. For a new episode, keep the
old address playable and give the new one a separate prompt word.

From the repository root with the root and system dependencies installed and
`ffmpeg` on PATH, run

```sh
node --test toons/fetch.test.mjs
node toons/pack.mjs
node toons/render.mjs
```

The last two commands write to `toons/out/`. Pass a folder as the first argument
to choose a destination. The renderer accepts `square` or `vertical` as a second
argument to print just one cut.

# The toon file and its player

From episode 02 on, a cartoon is data. One file in the `ac.toon` format holds
the drawings, the shots, the lines and the sound cues, and one player draws it
in Aesthetic Computer and in the movie renderer. The format is documented at
the top of `system/public/aesthetic.computer/lib/toon.mjs`.

| File | What it is |
| --- | --- |
| `system/public/aesthetic.computer/lib/toon.mjs` | The format and the player: `stage(toon, { canvas }).draw(ctx, frame)`. |
| `system/public/aesthetic.computer/lib/toon-voice.mjs` | A line as notes, one a syllable, for a character with no recording yet. |
| `system/public/aesthetic.computer/lib/toon-marks.mjs` | Drawings as strokes in time, so a symbol can draw itself. |
| `system/public/aesthetic.computer/disks/toon.mjs` | The piece. `toon woofbark` plays an episode. |
| `system/public/aesthetic.computer/disks/cel.mjs` | The recorder. Draw a symbol with a pen and save it as marks. |
| `toons/episodes/woofbark.mjs` | Episode 02: palette, symbols, script and shots. Run it to build the piece's copy. |
| `toons/takes.mjs` | Lists the script and records the lines that are missing. |
| `toons/film.mjs` | Prints an episode to a movie, a contact sheet or one still. |
| `toons/backdrops.mjs` | Prints a sample of every backdrop kind, the lens and the lamps. |
| `toons/offline.mjs` | Packs an episode into one HTML file that plays with no server. |

## What a shot can do

- **Camera.** Keys of `x`, `y`, `zoom` and `turn` with an `ease`. `ease: "hold"`
  cuts. `follow` tracks an actor, `drift` floats the frame, `shake`, `flash`
  and `iris` do what they say.
- **Depth.** Every backdrop layer and actor has a `depth`. 0 is stuck to the
  lens, 1 is the world, more than 1 is in front of it. Layers slide apart when
  the camera moves.
- **Focus.** Camera keys also carry `focus` and `blur`. A layer is blurred by
  how far its depth is from the focus, so a key can pull focus from the
  mountains to the cast.
- **Light.** `ambient` is the colour of the dark and can be keyed. `lights` are
  pools at a point or on an actor, with a `glow` that reads as the lamp itself.
  An actor with `shadow` gets a contact shadow that leans away from the light.
- **Motion.** `look` turns pupils toward an actor or a point. `stride` swings
  legs by distance covered. `drag` makes tails and hair follow late. A key's
  `hop` lifts the move into an arc. `smear` leaves ghosts on a fast move.
  `spring` is an ease that overshoots and settles.

Blur and light need scratch canvases. A browser has them. In node, pass
`{ canvas: createCanvas }`. Without them a toon plays sharp and unlit.

## Voices

A script line names an actor from AC's `say` voices and the text to read. A
line with `from` reuses another line's recording at its own `speed`, cut to
`words` or `max` seconds, and costs nothing. Recording is paid and is never
chained: list first, record on purpose.

```sh
node toons/takes.mjs woofbark            # what is recorded and what is missing
node toons/takes.mjs woofbark --take     # record the missing lines
```

Takes land in `toons/out/takes/<episode>/` and are never overwritten. Until a
line is recorded it plays as notes.

## Build, check, print

```sh
node toons/episodes/woofbark.mjs                    # build the piece's copy
node --test toons/toon.test.mjs toons/cel.test.mjs
node toons/film.mjs woofbark out sheet 20           # a contact sheet, every 20th frame
node toons/film.mjs woofbark out still:283          # one frame
node toons/film.mjs woofbark out both               # square and vertical movies
node toons/offline.mjs woofbark out                 # one HTML file, sound inside
```

Printing with blur and light takes about nine minutes for a one-minute episode.

## A plot

Episode 02 was first cut as a run of good lines from the notebooks. It did not
hold together. What fixed it was one rule and one want. The rule: whatever
Woofbark barks is drawn, and what is drawn is real. The want: the cat wants to
know how much. Every shot after that is caused by the one before it.
