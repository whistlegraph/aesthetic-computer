# raxhost

Draws a rax film recording (`.raxrec`) again, natively, to video. Rust and wgpu:
Vulkan on Linux (Mesa lavapipe where there is no GPU), Metal on a Mac, the same
code. No browser.

```
raxhost <take.raxrec> --out film.mp4 [--size 1080x1920] [--fps 60] [--frames a..b]
```

A take is what `rax/film/shoot.mjs --record` writes (`rax/export/recorder.mjs`):
`frames.jsonl`, one frame a line (camera, planet, ground, sky, and each model
drawn with its pose), and `meshes/<id>.bin`, each model once as the
`Float32Array` the page handed to `Projector.draw` (little-endian f32, six a
corner: x y z r g b; 72 bytes a triangle).

For each frame raxhost does what the page and its card do:

1. **Lays the frame out** as `rax/project.mjs` does with `card` on
   (`src/project.rs`, a port): pose, camera, near-plane cut, the small planet's
   bend with its halving, depth ranges, sliver widening. Output: the same
   triangle stream the page hands the card.
2. **Rebuilds the sky's dome** from the recorded phase (`src/sky.rs`, a port of
   `sky.mjs` and `sky-dome.mjs`); the recorder leaves the dome out.
3. **Draws it** with the WebGPU host's own two passes (`src/gpu.rs`, after
   `lens-host.mjs` `present`): the world flat and wide, whole at half sharpness
   and its middle sharp (the fovea), then through the lens. Both shaders are the
   production WGSL, written into `src/shaders/` by `tools/extract-shaders.mjs`.
4. **Reads the picture back** and pipes raw frames to `ffmpeg` (libx264).

## Build

Needs Rust (stable), `ffmpeg` on the PATH, and a Vulkan or Metal driver. On a
Linux box with no GPU: `mesa-vulkan-drivers` (lavapipe).

```
cd rax/host && cargo build --release      # target/release/raxhost
```

Do not build on a Mac that is short of disk: the `target/` directory is about
0.5 GB. The Oven builds it in under two minutes.

After `lens-host.mjs` changes, write the shaders again, from a clean copy of
the commit to match (a working tree can lag it):

```
git archive HEAD rax | tar -x -C /tmp/head
node rax/host/tools/extract-shaders.mjs --rax /tmp/head/rax
```

If the `Lens` or `Layer` struct grew, bring the two lists of numbers in
`src/gpu.rs` in line with `present`; raxhost stops at start when the sizes
differ. The shaders here are from `lens-host.mjs` at `dcd4101852`.

## Options

| Option | Does |
| --- | --- |
| `--out PATH` | An `.mp4`, or an image pattern (`frames/f%05d.png`, numbered by recorded frame). |
| `--size WxH` | Picture size. Default: `meta.json`'s size, else 1080x1920. Another aspect keeps the recorded vertical field of view. |
| `--fps N` | Video frame rate (60). Each recorded frame is one video frame. |
| `--by-time` | Sample the recorded clock once a video frame instead (a take recorded at a display's rate). |
| `--frames a..b` | Recorded frames a to b, both included. |
| `--fovea F` | Share of the wide picture drawn sharp (0.5, `view.mjs` FOVEA); 0 for none. |
| `--aa N` | Supersampling each way, 1 to 3 (1, as `view.mjs`). |
| `--fine N` | Picture pixels to a grid pixel, 1 or 2 (2). Sets the lens's sampler, colour split and smear measures. |
| `--plain` | No grade, grain or colour split. |
| `--no-overlay` | Leave out the film's fade and flash. |
| `--water Y`, `--pool X0,X1,Z0,Z1` | The lens's underwater look and its own water surface. See below. |
| `--crf N`, `--preset P` | x264 quality and speed (16, veryfast). |
| `--dump FILE`, `--try-planet R` | For `tools/check-projector.mjs`. |

## What matches production

- **Geometry and camera: exactly.** `tools/check-projector.mjs` lays a frame
  out with the game's own `Projector` in node and compares the triangle stream
  with raxhost's. On 13 checks (frames 60 to 1400 of `dive-on-two`, flat and
  with the planet forced to radius 24, 150 and 900) every position, depth and
  colour is the same float. This covers `draw`, `put`, `emit`, `unseen`, and
  the sky dome's corners and colours.
- **The lens's curve** (`sx`, `sy`, `lens`, `stretch`): the production shader.
  Side by side with the browser's frames, edges fall on the same pixels.
- **The sky**: dome, sun, moon, stars, skyline, at production's far depths.
- **The lens pass**: production WGSL as it is: air and haze, depth of field and
  film bokeh (from the recorded `focalLength`, `aperture`, `focusDistance`),
  the world's grade and vignette, grain, colour split at the corners.
- **The film's fade and flash** (`overlay.fade`, `overlay.flash`).

## What does not match yet

Not in a recording, so not drawn:

- **Textures.** The recorder keeps corner colours only. Stone, cloth, skin
  and paintings come out as flat, brighter colour. This is the largest
  difference in the picture.
- **Shadows.** The recorder leaves the shadow solids out.
- **Screens' marks.** A screen's pixels are drawn, but nothing says they are a
  screen: they get the world's grade, not the screen glaze and glow.
- **Glass, mirrors, metal shine, the marble roof, the deck's reflections.**
- **The hung planets** (drawn with `bends` off; `sky.planets` is recorded but
  not drawn here) and the HUD.
- **Water in the lens.** `--water Y` gives the underwater tint and wobble when
  the eye is below Y; `--pool` gives the WebGPU host's water surface. The dive
  room: `--water -40 --pool -8,8,-4,24` (`dive.mjs` CLIFF). Not checked against
  a browser frame. A take recorded through the WebGL host already holds the
  water's surface as a model; do not add `--pool` to it.
- **Lens values the view sets in play**: motion smear, `squint`, the lamp,
  radio waves, the bang, warble, `lost`, `scan`, `idle`. Zero here. With a
  film's camera the view sets none of the smear either.

Composed by the film's stage page (`film/stage.mjs`), after the world:

- **The tape look** (`film/tape.mjs`).
- **Captions, title cards, the crosshair** (`film/overlay.mjs`), and the dim
  under a card.
- **The stage's water tint** and **sound**.

Different by construction:

- **Depth's near share.** `nearest` comes from the triangles laid out, as the
  page counts its own; the card counts its resident shapes by their boxes. Only
  which of two close surfaces wins far off can differ.
- **Grid size.** The fovea and `--fine` assume a display of two device pixels.
  The browser's grid depends on the page's density setting.
- **Reference renderer.** The Oven's offline takes are drawn by the WebGL2 host
  (`lens-host-gl.mjs`) in SwiftShader. raxhost runs the WebGPU host's shaders.
  No WebGPU-host frame of the same take was at hand to compare pixel values.
- **The planet's bend** is checked against `project.mjs` in numbers only: no
  take has a planet (it is 0 since 2026-11-30).

## Check

```
node rax/host/tools/check-projector.mjs take.raxrec 700 js.f32 --size 540x960 [--planet 24]
raxhost take.raxrec --frames 700..700 --size 540x960 --dump rs.f32 [--try-planet 24] --out /tmp/f%05d.png
node rax/host/tools/check-projector.mjs --compare js.f32 rs.f32
```

## Speed

Measured on the Oven (8 cores, no GPU, lavapipe), 2026-12-12, while it was
also shooting a film in headless Chrome (load average 14 to 16):

| | Seconds a frame |
| --- | --- |
| raxhost, `dive-on-two`, all 1472 frames at 1080x1920 | 0.267 (392.9 s in all) |
| of that: laying out | 0.004 |
| of that: drawing and reading back | 0.247 |
| of that: handing to ffmpeg | 0.015 |
| raxhost, the same at `--plain` (120 frames) | 0.198 |
| Chrome (SwiftShader), `dive-group --offline --capture 540x960`, same minutes | about 2.9 |

So about ten times Chrome's rate at four times its pixels, on a busy box. A
frame holds about 4,000 triangles after culling; nearly all the time is
lavapipe shading the lens pass's pixels. Not measured: an idle Oven, a Mac
(Metal), or a GPU.

## Next: the client's own view code, natively

raxhost replays; it runs none of the game. `view.mjs` decides what to draw
each frame (bodies, rooms, smoke, the film's actors) and that is all
JavaScript. To run it without a browser:

1. **Embed a JS engine** (V8 through `deno_core` or `rusty_v8`, or QuickJS) and
   load the client's modules as they are. `Projector`, `planet`, `sky`, `paint`
   and the film modules already run in node.
2. **Give `view.mjs` a host**: an object with the `LensScene3D` surface
   (`scene.vertices`, `scene.uvs`, `present`, `room`, the texture layers, the
   resident shapes) backed by `src/gpu.rs`. The world pass and lens pass are
   already there; add textures (`textures.mjs` layers to the `pictures`
   array), the resident pipeline (`resident.mjs`), shadow solids with the
   stencil, and the HUD pass.
3. **Stand in for the page**: `canvas`, `performance.now` (virtual, for
   lockstep), `fetch` for assets, the session socket (or a recorded one), no
   DOM beyond what `view.mjs` and `client.mjs` touch. The film's stage needs a
   2D canvas for the overlay and a second pass for the tape look
   (`tape.mjs` is one GLSL fragment shader).
4. **Until then, record more**: skins (texture key and u, v), the screens'
   mark, the shadow solids, the lens values (`lensNow`) and the water level in
   `recorder.mjs` would close most of the list above with no engine embedded.
