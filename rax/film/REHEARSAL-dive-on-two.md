# dive-on-two: a rehearsal of the vertical dive (2026-12-12)

## The evidence

How long the audience waits for the first body to leave the lip, in the day's
cuts of the two-up dive (rax/film/out in the main checkout):

| cut | length | first jump at | what stands in front of it |
|---|---|---|---|
| prutti-jeffrey-dive.mp4 (first) | 20.1 s | ~10 s | the drop in @prutti's eyes, the dare, the count |
| rax-wrist-radio-dive.mp4 | 36.7 s | ~19 s | + the wrist radio, a wide on @jeffrey |
| rax-touch-slide-dive.mp4 | 47.3 s | ~25 s | + 7 s of wrist UI, longer on the drop |
| rax-dive-sunset-orbit.mp4 (latest) | 38.9 s | 20.4 s | 6 s wrist radio, 1 s wide, 4 s drop, two dare lines, 3.5 s orbit on the count |

Every cut added a beat in front of the jump. In a vertical Short the frame is
the cliff's own shape, and the strongest picture the film has (the water forty
metres down, our hands at the bottom of the frame) first appears at 7 s in the
latest cut, after the radio.

## The variation

`films/dive-on-two.mjs`, three changes, each a knob at the top of the file:

1. **Cold open on the drop.** Fade up already in @prutti's eyes, looking
   straight down (`OPEN_DOWN` seconds), then "bro. that's like forty meters."
   KPBJ still plays from @jeffrey's wrist for the bed, but it is never looked at.
2. **He goes on "two".** @prutti counts "three. two. one!"; @jeffrey leaves
   `GO_AT` seconds into the clip (1.0 is on "two"), the room slows to `SLOW`
   as he goes while the count keeps the voice's own time, the eye follows him
   off the lip, and "one!" is said to an empty ledge. @prutti runs off
   `PRUTTI_AFTER` seconds after the count, yelling. The jump lands at about 8 s.
3. **One lens story** in the eye: 18 mm, a push to 84 for "i'm gonna do it.",
   back to 18 for the count. Then dive-group's tail: a second in each screaming
   face, the drone down past the stairs, two splashes, the water, the card.

Every line reuses a clip already in `voices/`; nothing to generate.

## Running it here (Neo)

The main checkout is behind origin/main and its `shoot.mjs` predates lines,
cues and ramps, so this export of origin/main (see `../../EXPORTED-FROM`)
carries the film:

```
cd /Users/jas/ac-worktrees/rax-film-src
node rax/film/shoot.mjs dive-on-two --chrome      # a visible Chrome of its own; the film's hour (sunset) applies
```

Takes land in `rax/film/out/` of the export, never beside the existing cuts.
Edit the knobs, shoot again, compare. `--chrome` is the mode that honours
`hour`; `--open` uses the real clock.

## Offline on Oven (2026-12-12, later: "i thought we could do an offline renderer")

Real-time headless shooting on Oven drew 12 of 2400 frames, so the day went
into `shoot.mjs --offline` instead (film README, "Offline"): the production
client in Chrome's headless shell under frame control, the page's clock
virtual, the room stepped one tick a frame, every composed frame sent up the
control line to ffmpeg. No GPU, no wall time in the loop, every frame drawn.

```
node rax/film/shoot.mjs dive-on-two --offline --capture 270x480 --look none --size 540x960 --record
node rax/film/shoot.mjs dive-on-two --offline --capture 540x960 --record      # full size, tape look
```

Quick takes (270x480 world, 540x960 film, no tape) take about 6 min on Oven
alone and give 1473 frames, 0 missed, 1458 room ticks, 28 sound cues and the
radio. Four things had to be learnt from broken takes, all now in the code:
the client's `now` is the frame timestamp, wall time unless the frame is
stamped with the page's clock (it showed "rax is shutting down" and broke the
picture by depth for a whole take); the GL fence poll in lens-host-gl.mjs ran
the virtual clock on while SwiftShader worked (the stage now finishes the
card inside the frame); a cast member standing still for 180 s of wall time
lost its seat (room.mjs idle rule, off under the film clock); and the
heartbeat would have cut a page that answers no ping between frames.

Determinism, measured (`compare-takes.mjs`, draws matched as a set by mesh
content and place): two offline takes of this film agree tick for tick in the
room (1458 ticks each), the camera agrees to within 1 cm in 95% of frames
(worst 7 cm), and at a 10 cm tolerance the median frame has every draw in both
takes. What stays different is the splash: random spray particles around the
water line (a third of all draws, concentrated in the fall's last seconds) and
sub-centimetre pose interpolation on bodies. Seeding the page's particles would
close the rest. The pump waits for each move's ack and for the page to hold the
stepped tick before a frame; before that the jump landed a tick apart.

Takes (Oven, out/): `dive-on-two-540x960-20261212T232840` and `…T234203` (the
pair, recorded), `dive-on-two-20261212T232325` (full size, tape look, 1 h). On
Neo: rax/film/out/dive-on-two-offline-oven-1080x1920-20261212.mp4 (338 MB) and
the quick one beside it.

Open: a GPU take for the offline-versus-GPU check. Neo's real-time takes today
stalled (the server silent for seconds, the opening held 16 s), so the one GPU
recording is not a reference; shoot it on a quiet GPU host at the same
`--capture`, then `compare-takes.mjs offline.raxrec gpu.raxrec --by-time`.
The headful camera window now scales the page to fit the screen (Jeffrey:
"the viewport is always messed up"), checked on Neo at 38%.

## On Oven (2026-12-12, after Jeffrey said "carry to oven")

The lane's copy lives in `/home/oven/rax-plays/dive-20261212.uhlHTO/origin-main/`
(this export, voices and all; node_modules symlinked to /opt/oven/native-git).
The staged `rax/` beside it is the older pipeline (no lines, cues, voices or
eye shots) and cannot shoot this film.

Oven has no GPU and no display. `shoot.mjs` there takes `RAX_FILM_HEADLESS=1`
(Playwright's Chromium, headless, WebGL2 through SwiftShader):

| capture | look | frames drawn in a ~40 s take |
|---|---|---|
| 540x960 | tape | 12 (one 14 s stall) |
| 270x480 | none | 106 (about 2.6 a second) |

A bake needs the page to have drawn each frame, so neither recording is a
film. Record the camera page on a machine with a GPU (Neo drew it at 60 fps)
and bake or mix on Oven; the oven's `/rax-film` worker exists for that split.
