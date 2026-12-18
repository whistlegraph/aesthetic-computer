# A shared brush library for AC and No Paint

One brush can serve two interactions. In AC, drag to preview and lift to
commit. In the No Paint piece, the machine proposes a mark. **No** discards
that preview. **Paint** commits the displayed frame. AC's `no` and `yes`
still undo and redo committed edits.

## Nudge

Try `nopaint playlist np:line np:box np:@jeffrey:loop:2 np:spin`.
Drag anywhere on the painting to adjust the preview. It stays paused on
the frame you grabbed. Shift+arrow fine-tunes the active handle. Space
resumes motion. Press Left or N to discard, Right or P to paint. Tap the
painting to open Done. Only accepted marks enter the recording.

| Brush | Drag |
| --- | --- |
| Line | Alternate start and end. The curve follows the moved endpoint. |
| Triangle, Dark Window | Move the next vertex or window. |
| Box, Ellipse | Alternate placement and size. |
| Spin | Rotate about the center. Shift+arrow turns one degree. |
| Mirror | Drag horizontally to move the reflection axis. |
| Zoom, Recurse, Quicksand, Breathe | Move the center. |
| Blur, Invert and other full-image filters | Limit the effect to a movable circle. This is an AC extension. |
| Stamps, loops, AC pictures, moving brushes | Slide the visible mark. |

In direct tools such as `np:line` or `softy`, hold to preview, drag to
adjust and release to paint. Each press starts a new stroke.

## Addresses

| Prompt | Result |
| --- | --- |
| `np:@jeffrey:stamp` | Browse the 31 still stamps with ← and →. |
| `np:@jeffrey:stamp:7 3 mirror` | Place the seventh stamp, mirrored at 3×. |
| `np:@jeffrey:loop:2` | Hold to animate. Lift to keep the displayed frame. |
| `np:@jeffrey:loop:2:3` | Always place frame three. |
| `np:sprite:walkerella:2:3` | Select WalkerElla, animation two, frame three. |
| `np:texture:auraparticles:1:1` | Use the original particle texture. |
| `np:ac:painting:dzc 1` | Use the finished AC painting at its original size if public. |
| `np:ac:painting:dzc:loop` | Hold to play the drawing. Release to stamp the visible step. |
| `nopaint ac:painting:dzc:loop:97` | Propose step 97 of the public recording. |
| `np:softy`, `np:blur` | Use the namespaced proposal as an AC brush or effect. |
| `nopaint ac:painting:dzc` | Propose that image on the current painting. |
| `nopaint mix np:walker ac:bits ac:shape` | Shuffle just those three brushes. |
| `nopaint:123 playlist np:@jeffrey:loop:2 ac:painting:dzc np:frame` | Visit the three sources in order with seed 123. |
| `nopaint mix` | Shuffle the 35 Classic operations and two additional AC brushes. |
| `nopaint playlist np:all ac:all` | Try all 37 in order. Press N for the next brush. |

Addresses start at one. A final frame number freezes an animation.
In the stamp tool, **[** and **]** halve or double scale, **M** mirrors,
and **Space** restarts an unpinned loop after stepping through its frames.
The prompt is the URL path, with spaces written as `~`. The No Paint piece
can use the same path on either host, for example
`/nopaint~mix~np:walker~ac:bits`. Plain `nopaint` retains its Line session.
The original Construct game still occupies `nopaint.art/` and `/classic/`.

## Where the systems meet

| Layer | Responsibility |
| --- | --- |
| [Asset index](../system/public/aesthetic.computer/lib/np-library.mjs) | Resolve a historical address to a sheet, crop, origin and timing. |
| [Media source](../system/public/aesthetic.computer/lib/np-source.mjs) | Load only the selected sheets or one explicitly named public painting. Record attribution and the frame shown at commit. |
| [Brush registry](../system/public/aesthetic.computer/lib/np-brushes.mjs) | Register versioned renderers once. Map `np:box` to AC Box and `np:frame` to AC Frames. |
| [Nudge](../system/public/aesthetic.computer/lib/np-nudge.mjs) | Adjust the original score by the drag distance in painting pixels. |
| [Picker](../system/public/aesthetic.computer/lib/np-picker.mjs) | Select a weighted mix or a fixed sequence. Keep the original seed and selection in the session address. |
| [Painting](../system/public/aesthetic.computer/lib/nopaint-pieces.mjs) | Store the accepted score and pixels. An overlay keeps its crop. A filter keeps a complete replacement. |
| [Recording](../system/public/aesthetic.computer/lib/painting-png.mjs) | Preserve straight RGBA in unscaled PNGs. Recording playback can work without the source painting or sheet. |

The same [proposal contract](nopaint-brush-proposal-contract.md) serves the
AC `np` tool and the No Paint piece. An owner supplies a seeded score and
either a renderer for a scratch buffer or an effect for a copy of the accepted
pixels. The host controls the clock, input, undo, authentication and saving.
The new picker advances the 60 Hz score once per two AC simulation ticks.
An explicit playlist preserves order even when a filter has no visible effect.

The 19 original stamp credits are archival names. A matching AC handle does
not imply ownership. The index covers 668 stills, 16 loops with 73 frames,
451 other sprite frames and 10 single textures. UI sprites and textures
require explicit addresses. The ordinary mix never searches user accounts.
The public painting lookup uses the same visibility filter as the media
browser. Hiding a source blocks subsequent selections. Accepted marks retain
their own pixels, like any other raster edit.

The plain painting address fetches the finished PNG. An explicit `:loop`
loads the recording once for the selection, including any pinned steps.
The step numbers follow the AC viewer through undo, redo and size changes.
Playback aims for four seconds per drawing at 6–60 steps per second. The
picker retains up to 16 megapixels of AC source images. An absent recording
or invalid step leaves the painting intact.

## Compatibility limits

- The 35 names cover Classic's weighted picker. Recovered art and geometry
  coexist with adapted movement and effects. Blur, Noise and directional
  Wipe are AC interpretations. Classic's original command grammar and
  every plugin effect have not been reproduced.
- Camera, Load and Playlist are manual actions in Classic. Camera stays
  device-controlled. The AC painting source and ordered picker cover
  selection by code and explicit sequences respectively.
- Ordinary AC `line:5 purple` still takes direct pen input. `np:line`
  produces a generated stroke. The original unqualified tools keep their
  existing meanings.
- Shared formats work across hosts. Browser storage and login sessions
  remain origin-specific. Use an authorized WIP or a published painting
  code to take work between hosts.

## Next integration

Keep the compiled Classic game intact. A Classic prompt adapter could request
a named AC proposal, receive a preview, then send the same Paint or No decision
as the newer piece. Feed accepted pixels and credit into Classic's existing
step recorder. Give user media a deliberate selection or opt-in collection.
Do not infer consent for random sampling from a handle or a public profile.

## Verify

```sh
node toolchain/nopaint/index-sprites.mjs --check
node --test system/tests/painting-{library,png}.test.mjs
```

With the private No Paint product linked, run the browser test against a
local server in a second terminal. It uses generated media and mock uploads.

```sh
node tests/browser/ac-static-server.mjs system/public/aesthetic.computer 8892
AC_TEST_URL=http://127.0.0.1:8892 node tests/browser/nopaint-library.test.mjs
```

The generator checks each crop, the existing stamp manifest and every sheet
hash against the local export. Regenerate with `node toolchain/nopaint/index-sprites.mjs`.
Keep the original order stable. A replacement archive needs its own version
if frame numbers would change.
