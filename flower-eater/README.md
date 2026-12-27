# Flower Eater

Tap or press Space when her hands reach a flower. The first tap takes the first bite.
After one minute she looks up at the picture. The flowers along its lower edge record
when you ate. A cross is a bite of air.

| AC prompt | What happens |
| --- | --- |
| `flower-eater` | Walk today’s meadow, shared by UTC date. |
| `flower-eater 2026-12-27` | Return to a particular meadow. |
| `flower-eater last` | Watch the last walk completed on this device. |
| `rax flower-eater` | Play the cartridge on the jukebox. |

On a controller use a face button or RT. At the end, Space plays again and R or
X replays the walk. Tap during a replay to skip to the finished picture.
In AC, S saves a 1024 × 1024 PNG and L copies the replay address. Neither action
changes a No Paint canvas.

## Build locally

From the repository root with Node installed, run `node flower-eater/build.mjs`.
Open `tmp/flower-eater/flower-eater.html` offline or drop
`tmp/flower-eater/flower-eater.oskie` into the AC player. Open `tmp/flower-eater/watch.html`
to replay the [29-bite test walk](2026-12-27.flowerdemo). On the offline page,
reload after a walk to watch it again. The cabinet has no file or clipboard controls.

The [AC piece](../system/public/aesthetic.computer/disks/flower-eater.mjs) and
[cartridge](../system/public/aesthetic.computer/lib/flower-eater/cartridge.mjs)
share the [walk](../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs)
and [pen](../system/public/aesthetic.computer/lib/flower-eater/pen.mjs).
Rax [packs the same source](../rax/flower-eater-bundle.mjs) on request.

```sh
node --test --test-concurrency=1 flower-eater/*.test.mjs tests/sample-startup.test.mjs rax/test/cop.test.mjs rax/test/oskie-panel.test.mjs
```

## What survived the old game

The [2015 pencil drawing](https://drawings-rey-sc.jas.life/drawings/flower-eater)
and [tall ink drawing](https://drawings-rey-sc.jas.life/drawings/tall-flower-eater)
have the reaching arms, staring eye and falling stars. The game was already in C
that year. In [MOOD’s overworld](https://github.com/whistlegraph/mood/blob/b0946aaf71331bc6f1938f1a06124c6695ffef7d/src/fe/feZ_overworld.c)
`LEFT` and `RIGHT` split the legs, `WAIT` moves the arms and `EAT` opens the
mouth. [The drawing routine](https://github.com/whistlegraph/mood/blob/b0946aaf71331bc6f1938f1a06124c6695ffef7d/src/fe/feD_the_flower_eater.c)
turns the eye stamp 45 degrees. The [2017 web project](https://github.com/whistlegraph/flower-eater.com)
gives us one button. Here the walk and reach are automatic, leaving the player the bite.

A [second MOOD experiment](https://github.com/whistlegraph/mood/commit/f32ab7d7da803461fe1542a89f9aa7b7c95fab05)
has her eat spiders and throw flowers that leave marks behind. That idea of a
lasting mark returns here in the print.

The 2015 Maskware Bed Sheets give three different rules.

- Walking through **Moon**’s starry shadow turns the meadow to night. You can leave it on the stem.
- Eat **Sun** at night and daylight returns one second later. A Moon grows back behind her.
- **Mirror** appears once. The original reversed left and right. Here the meadow flips for eight seconds and her reflection walks under her.

The chalkboard demonstration puts a drawing in each blossom and mixes the drawings
after she eats. Each new impression carries the previous glyph in its middle.
The Mirror glyph uses the strokes of Base Flower Eater, recording 60 in the
[Rax Wand library](../rax/flower-seeds.mjs). The serrated paper edge comes from the
[2019 drawing workshop](https://processingfoundation.org/blog/making-the-most-out-of-processing-community-day-los-angeles/)
handout. The mood and drawing connect to
[the 2019 role-painting game](https://whistlegraph.org/fle8).

The voice is Jeffrey Alan Scudder’s [2021 Flower Eater whistlegraph](https://whistlegraph.org/flwe).
One bite releases one cut from [the processed performance](../pop/flwe/README.md).
The [cue sheet](../system/public/aesthetic.computer/lib/flower-eater/voice.mjs) is in
milliseconds. Only recutting the included reel needs the local `pop/flwe/vox` WAVs
and LAME. Run `node flower-eater/bake-voice.mjs` for that.

## Replay v1

`ac.flowerdemo` stores a build number, UTC day and accepted press ticks, including
misses. The [simulation](../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs)
runs 3,600 ticks at 60 Hz. AC supplies two updates per tick. A press at tick zero
starts the walk. A second press within 24 ticks is ignored. The address encodes
the gaps in base 36, so `flower-eater~2026-12-27~v1-0-3c` means ticks 0 and 120.
Screen size, sound loading and render timing never select a flower. The link carries
the performance without an upload. The [August plan](CONCEPT.md) describes later
ideas for hosting runs and sharing ghosts.
