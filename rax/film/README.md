# rax film

Scripted films shot inside rax: actors that walk and ride on cue, a camera
the script directs, titles and captions, and a recording at the end.

```
node rax/film/shoot.mjs tower          # a take of films/tower.mjs
node rax/film/shoot.mjs tower --open   # …and open the camera page in Chrome
```

`shoot` starts a private rax (fresh state, a cast that signs in by name; no
production data), prints a camera-page URL, and waits for that page. Open it
in a Chrome window that stays visible and in front: a browser stops drawing a
tab it thinks nobody can see, and `shoot` fails any take with a stall in it.
The take lands in `rax/film/out/<film>-<time>.mp4` (1280 × 720, 60 fps;
`--size 1080x1920` shoots a vertical one for Shorts; `--look tape` records
it through the tape, below, and `--look none` without it). A film with lines
or a radio comes out with sound (see Sound, below); any other film is picture
only.

`--chrome` drives a camera page of its own (Playwright), so no hand is
needed; on Linux run it under `xvfb-run` (a headless Linux Chrome has no GPU).
`--cache dir` answers the page's aesthetic.computer requests from files
(`index.json`: `{ url: file }`), for a box that cannot reach it. `--record`
also writes `<take>.raxrec`, the take as data for Blender (`rax/export/README.md`).

## A game from its tape

```
curl -O https://rax.ac/tapes/<file>            # the names are at /tapes
node rax/film/game.mjs <file> out.mp4 [--from s] [--seconds s] [--size 1280x720] [--seat n] [--handle name] [--raw] [--quick]
```

A co-op game (Foundry, Silt, Blackout) as an mp4 with its sound, through the eyes of whoever
held `--seat` (0). The production page draws it: a private rax seats the player and sends the tape's
snapshots in place of the match's. It runs in real time and needs a GPU. The sound is recorded
and never played. `--handle` names the player.

The video is cut as it is made (`game-cut.mjs`):

- It starts a second and a half before the player first moves.
- The page shows the game and none of the machine's readings or key reminders.
- The body's path is evened out where its inputs reached the room in clumps.
- The view steps back behind the body as each room is entered, with the room's name, and on a kill of two or more.
- The last kill plays at half speed.
- A card at the end says who played, the kills, the deaths and the time.

The tape is played twice: once at its own speed for the sound, and once at half speed for the picture,
which is then run at double. A page that cannot draw sixty frames a second in real time still gives
every sixtieth its own frame. `--quick` keeps the first take's picture and takes a third of the time.

`--raw` is the take as it was played, with none of that. The last line it prints is what it made,
as JSON; `lookOff` is how far the view was from the tape's look, in degrees.

A tape keeps how the origin stood (`origin`) and each body on the ticks between its frames (`mid`),
so a body and its look have sixty a second. A tape from before that is drawn through its thirty.

`node rax/test/film-game-browser.mjs` plays a game in a real page, tapes it and makes the video.

## Writing a film

A film is a module in `films/` (see `films/tower.mjs`):

- `handles`: who has a floor of the tower. `set({ tower, store })` dresses the
  stage before the camera is up.
- `direct(d)` is the screenplay, top to bottom:
  - `const a = await d.cast('jeffrey', { at: [x, z], facing })`
  - 🛵 `await a.mount()` (B: on the cabin bike), `await a.lift(seconds, ±1)`,
    `await a.flyTo(x, y, z, { pace })` (y at the eyes)
  - `await a.walkTo(x, z, { pace })`, `a.face(bearing | [x, z])`, `a.jump()`,
    `a.say(text)`, `await a.ride('home' | 89 | '@handle' | 'g')`,
    `await a.take(89)`, 🙋 `a.emote('wave' | 'cheer' | 'point' | 'clap', seconds)`
    (`../emotes.mjs`: the room holds it on the body, so every page sees the
    arms do it; `point` points along where the actor looks)
  - `d.camera.shot({ kind: 'still' | 'move' | 'follow' | 'orbit', … })`
    (`camera.mjs` lists every field), `await d.camera.cut(room)`,
    `d.camera.open()`, `await d.camera.sees(handle)`. A shot of
    `kind: 'eye', who` looks out of that actor's own eyes, eased after its look
    (`turn`, per second) and bobbing as it walks: the stage draws that body as
    rax draws your own, set back from the eye, with no head and no name, and
    its hands up in the picture (`films/dive-pov.mjs`).
  - `await d.card(title, sub, seconds)`, 🟥🟩🟦 `await d.mark(sub, seconds)`
    (the rax mark typed on as the game draws it: `overlay.mjs` paintMark),
    `d.tags(on, scale)` (names over heads, `scale` HUD pixels to each of
    theirs), `d.caption(text)`,
    `d.counter(from, to, { label })`, `await d.fade(to, seconds)`
  - 🗣️ `await d.line(actor, text)`: one of the film's `lines`, spoken in the
    actor's voice with its words as a subtitle and their mouth moving with
    it (a jaw pose every 40 ms from the voice's loudness, drawn by view.mjs
    as the Origin episode's are); the director waits it out.
    💥 `d.cue('splash', actor)`: a sound the world makes there, now.
    `d.cue('scream', actor)`: rax's own fall scream from that mouth (wide
    open), sliding down in pitch, cut off at that actor's next splash.
  - 👁️ The fall screen: `d.hud({ crosshair: true })` puts a body's crosshair
    in the middle of the frame (off with `false`); `d.flash(seconds)` whites
    the frame out and lets it go, for a hit.
    `d.unseen(actor)` stops drawing an actor while the camera looks out
    of their eyes (`d.unseen(actor, false)` brings them back).
  - ⏱️ `await d.ramp(rate, seconds)`: slow motion in the world itself. The
    room's clock (the server runs with `debugClock: 'film'`) eases to `rate`
    (1 is real time, 0.3 under a third), so every body slows and the actors
    send one command per room tick. The camera keeps real time. sound.mjs
    plays the radio and the scream on the room's clock, so slowed they sound
    lower, as tape does.
  - `d.weather({ rain, snow, cloud, wind })`: the sky for the take.
  - `await d.roll()` starts the recording; returning from `direct` ends it.

## Offline: a take with no GPU, the same frames

```
node rax/film/shoot.mjs dive-on-two --offline [--capture 540x960] [--record]
```

`--offline` shoots the film without wall time in the loop, so a box with no
GPU and no display (the oven) draws the same film as a Mac with one; it only
takes longer. Nothing is forked: it is the production client in Chrome's
headless shell under frame control (`HeadlessExperimental.beginFrame`, the
page's clock virtual), drawing through its own WebGL2 backend (SwiftShader in
software). The pieces, each one frame at a time:

- `clock.mjs`: the director's and the actors' clock, virtual offline; every
  `wait`, `line`, `ramp` and walk sleeps on it and wakes when the frame comes.
- `server.mjs` `app.clock`: the room's clock stops taking wall time and
  steps by request (`step(ms)`, one room tick a frame at 60; a `ramp` steps
  less a frame, so slow motion holds); each actor sends exactly one command a
  tick.
- `stage.mjs`: the composed frame (titles, words, the tape) goes up the
  control line as raw pixels instead of into a MediaRecorder, and ffmpeg
  writes the film at the film's own rate. `--capture` draws the world smaller
  (the stage still composes at the film's size); `--record` keeps the draw
  lists as data, as ever.
- Three clocks had to be told apart before a take came out whole, and the
  rules are in the code (shoot.mjs `offlineTake`, stage.mjs, server.mjs):
  the page's timers are virtual, but a frame's timestamp (what
  `requestAnimationFrame` hands the client as `now`) is wall time unless
  the frame is stamped with the page's own clock, so the client thought the
  server silent for minutes and showed its outage screen; the card's work
  is finished inside the frame, since the GL lens host polls a fence on a
  timer and the poll ran the virtual clock on while SwiftShader worked;
  and the room's wall-time rules (the idle seat at three minutes, the
  heartbeat) are off under the film clock, because a take spends minutes of
  wall time on seconds of film.
- `compare-takes.mjs a.raxrec b.raxrec`: two recordings frame by frame, the
  same models in the same places under the same camera, within an epsilon.
  An offline take checked against a GPU take of the same film is the machine's
  word that the frames are the game's; pixels then differ only by rasteriser
  rounding.

## Sound

Everything a film hears comes from something in the world, heard from the
lens (`films/dive.mjs` uses all of it):

- `voices: { handle: 'male:3' }` and `lines: [[handle, text, { scream }]]`.
  `node rax/film/voices.mjs <film>` makes the lines before a shoot through
  aesthetic.computer's `/api/say`, into `voices/` (kept in git, so a shoot
  never waits on the network). A voice is an ElevenLabs stock one
  (`'male:3'`, `'female:2'`) or a consented clone by name: `'jeffrey'`, or
  `'prutti'` (Pruttivox: it needs a signed-in handle in `~/.ac-token`, and
  Prutti hears every clip and can veto it). A film made public with a clone
  in it says its voices are synthetic.
- `hand: { shake, float }`: laid under every shot, for a film held by hand
  all through (a shot's own `shake` or `float` wins).
- `tagScale`: names over heads that many HUD pixels to each of theirs, from
  the first frame (3 reads on a phone at 1080x1920).
- `look: 'tape'`: every frame, words and all, is recorded through
  `tape.mjs`, one WebGL2 fragment shader: a camcorder tape on a tube. Rows
  jostled by tracking, colour smeared wide and late (YIQ, as NTSC carries it),
  ringing sharpened edges, the head-switching tear along the bottom, then the
  tube's persistence, bloom, shadow mask, curve and corners, with the prompt
  glaze's scanline crawl and rolling bar. Without WebGL2 the stage says so and
  the take is clean.
- `radio: { who, station }`: that actor's wrist plays a station (`rax-radio`,
  the default, `kpbj` or `r8dio`, or any stream's address). `shoot` records the
  station live from before the roll to the wrap, and keeps what was on air
  (`radio.now`) in the take's sound sheet.
- The camera page logs the camera's pose and everyone's place every frame
  (`<take>.blocking.json`); the director logs each line and cue
  (`<take>.sound.json`). `sound.mjs` mixes them: each source quieter and
  softer with distance, panned against the lens, late by the time sound takes
  to arrive; a voice from the front of its face and sent the way the face
  looks (quieter and duller turned away: 2.5 dB down at the side, 6.5 dB
  behind, the top going first), and heard with two ears (the far one later by
  up to 0.66 ms, and in the head's shadow); the radio through a wrist speaker, ducked under talk; wind with
  the drone's speed; −14 LUFS. `node rax/film/sound.mjs <take>.mp4` mixes a
  take again.

## Parts

| | |
|---|---|
| `camera.mjs` | where the camera stands for a shot at a moment (pure; tested) |
| `actor.mjs` | a scripted player over rax's own socket |
| `stage.mjs` | the camera page: director's camera, titles, recorder |
| `shoot.mjs` | the private server, the director's commands, the transcode |
| `voices.mjs` | a film's spoken lines, made before the shoot |
| `sound.mjs` | a take's sound, heard from the camera |

The client loads `stage.mjs` only at `?film`, and only `shoot.mjs` serves it.
A camera page joins with `watch=1`, which looks on without a seat.

## Finish an Origin episode

In the Origin room, `/episode clean <take-id>` plays the recorded camera and room audio with the HUD off. Capture that feed from the first tick to the last and keep it as the clean master. `/episode clean` follows a live take when one is rolling. Use `/episode replay <take-id>` for the captioned monitor.

Run the finishing pass from the repository root with the matching room tape. The pass uses the recorded speaker cues to draw the same centered dialogue as the camera. It writes a new MP4 and a WebVTT caption file beside it.

```sh
node rax/film/finish-episode.mjs clean.mp4 origin-take.jsonl.gz lesson.mp4
```

### Camera OS in Origin

Open **Camera OS** on the wrist or enter `/episode monitor` to step up to the camera screen. **View** follows the current show or replays the last take. **Rec 4s** records the camera picture and the game mix. The signed-in director, @jeffrey, owns each posted clip.

- `/episode clip 4` records one to five seconds. Use `/episode clean` first for a clean master, or `/episode replay` for the character dialogue in the camera picture.
- `/episode splice !first !second` posts an edit in the supplied order. **Edit** uses the clips posted in this session. Camera OS edits can run up to 30 seconds.
- `/episode retry` finishes a pending upload after a network failure.
- `/episode screen !code` previews a baked camera tape. **Play** enables its sound. `/episode premiere !code` sets the keeper’s selection on the Origin screen for everyone in that room, including later arrivals.

### Filming the bowl

*Again!* uses one drone and records its whole flight. It moves from the faces to the front wheels, rises over the shoulder, then drops to street level. At 18 seconds it races to the rim, dives under the flipping deck, and pulls out for the landing. Each transfer keeps the camera rolling.

Choose **Slow** in Camera OS or run `/episode slow <take-id>` to play the recorded speed ramp. The archive samples the flip at 60 Hz and the rest at 30 Hz. The edit slows to 46% while the lens zooms from 32 to 50 mm under the board. Camera OS records the result to the usual 30 fps tape with the game mix. `/episode slow clean <take-id>` plays this edit without captions. Pass `--slow` after the output filename when finishing that clean master.

The episode records the drone’s position, aim, roll, focal length in millimetres, focus distance in metres, and aperture. Rax projects the lens against a 24 mm short-axis gate and uses the scene depth buffer for focus. The lens hangs in a two-wire yoke under the drone. Acceleration and pans load a damped spring that rolls the camera back toward level. Dialogue is drawn after the lens pass. Mouth poses use the room clock and the amplitude of the recorded line, so a muted spectator sees the same performance.

The camera mic picks up live RAX RADIO from an audible wrist speaker. The skater has it on in *Again!*. Distance and wrist volume determine which set comes through, headphones keep a player's station private, and dialogue ducks the broadcast. The wheel recording, voices, and wrist speaker share the camera's tape warble. A fresh replay tunes in live; a posted tape keeps the broadcast captured during that pass.

A director’s `follow`, `still`, `move`, or `orbit` shot can use the same lenses. For example, `{ kind: 'follow', who: 'jeffrey', side: 2, back: 1, focalLength: 18, focalLengthTo: 35, aperture: 8, apertureTo: 2.8, seconds: 2 }` eases from a wide tracking shot to a tighter view over two seconds. Focus follows the subject unless the shot sets `focusDistance`. Set `focusDistanceTo` to pull focus to a second distance.

| Reference | Shot choice in *Again!* |
| --- | --- |
| Powell Peralta, *The Bones Brigade Video Show* (1984). [Watch on YouTube](https://www.youtube.com/watch?v=CQyneVJN9yw) | Alternate a view that establishes the spot with a close reaction from someone watching. |
| Blind, *Video Days* (1991). [Gonzales’s part, 6:14](https://www.youtube.com/watch?v=vuYy1Fim-JU&t=374s) | Roll low beside the board on the approach. Keep enough depth of field to see the edge ahead and the wheels meeting concrete. |
| Supreme, *cherry* (2014). [Watch on YouTube](https://www.youtube.com/watch?v=PZ6gT4ZcuXk) | Move from a tight portrait to a view across the obstacle. The drone climbs above the coping to show where the skater lands. |

The episode camera prints the Pacific filming date and 24-hour time in amber LEDs at the top right. Pausing, seeking and slow motion follow the recorded room tick. Clean mode leaves the graphics for the finishing pass. New takes of *Again!* cast PruttiVox as the Skater and Jeffrey as the Coach. Archived takes keep their original voice cues.
