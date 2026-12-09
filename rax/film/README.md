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
The take lands in `rax/film/out/<film>-<time>.mp4` (1280 × 720, 60 fps, no
sound yet).

`--chrome` drives a camera page of its own (Playwright), so no hand is
needed; on Linux run it under `xvfb-run` (a headless Linux Chrome has no GPU).
`--cache dir` answers the page's aesthetic.computer requests from files
(`index.json`: `{ url: file }`), for a box that cannot reach it. `--record`
also writes `<take>.raxrec`, the take as data for Blender (`rax/export/README.md`).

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
    `await a.take(89)`
  - `d.camera.shot({ kind: 'still' | 'move' | 'follow' | 'orbit', … })`
    (`camera.mjs` lists every field), `await d.camera.cut(room)`,
    `d.camera.open()`, `await d.camera.sees(handle)`
  - `await d.card(title, sub, seconds)`, `d.caption(text)`,
    `d.counter(from, to, { label })`, `await d.fade(to, seconds)`
  - `await d.roll()` starts the recording; returning from `direct` ends it.

## Parts

| | |
|---|---|
| `camera.mjs` | where the camera stands for a shot at a moment (pure; tested) |
| `actor.mjs` | a scripted player over rax's own socket |
| `stage.mjs` | the camera page: director's camera, titles, recorder |
| `shoot.mjs` | the private server, the director's commands, the transcode |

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
