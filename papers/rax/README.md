# rax papers and documents

Posters, cards and papers about rax. Game docs stay in `rax/` (`rax/INPUT.md`
is the source for every control named here).

| path | what |
|---|---|
| `posters/` | three 36 × 24 in sheets: controls, tricks, capabilities |
| `cards/` | the same data as fourteen 4 × 6 in cards |
| `../arxiv-rax-addys`, `../arxiv-rax-enemies`, `../arxiv-rax-lattice`, `../arxiv-rax-naming-play` | the rax papers |

## Posters

Two builds of the same three sheets:

- `posters/rax-io.pdf`: vector diagrams.
- `posters/rax-io-illy.pdf`: fifteen coloured-pencil modules, five a sheet, each a 3:2 drawing.

PDFs are not in git. Build them:

```
cd papers/rax/posters
python3 figures/make-poster.py          # writes rax-io.tex and rax-io-illy.tex
xelatex -no-shell-escape rax-io.tex     # run twice
xelatex -no-shell-escape rax-io-illy.tex
```

| file | role |
|---|---|
| `figures/rax-io-v1.tex` | the data: every key, button, trick and output. Edit here. |
| `figures/make-poster.py` | lays out both poster builds from that data |
| `figures/make-cards.py` | writes `../cards/rax-io-cards.tex` (`--safe` adds safe zones) |
| `figures/illy-*.jpg` | the fifteen drawings; `*.illy.json` beside each holds its provenance and check |
| `figures/obj-*.png` | real models, cut from aesthetic.computer/$code pages |
| `figures/capture-codes.mjs` | captures those model pages |
| `figures/capture.mjs` | runs a local rax and screenshots things in the game |
| `aesthetic-eye.json` | visual review of `rax-io.pdf` |

### The fifteen modules

| sheet | modules |
|---|---|
| controls | keys-left, keys-right, pad, glass, headset |
| tricks | onfoot, air, skateboard, monowheel, bike |
| capabilities | screen, sound, voice, tapes, lookon |

### Change or add a drawing

1. Change the data in `figures/rax-io-v1.tex` and rebuild `rax-io.pdf`.
2. Crop the vector module to a PNG. That crop is the data reference.
3. `illy_generate`: pipeline `marketing`, `gpt-image-2`, quality `high`, size
   `1536x1024`. References: the crop, `figures/illy-skateboard.png` for the
   hand, and a model render or portrait when one is drawn. List every label
   and button in the prompt, in order, and end with "no other words".
   The call times out after a few minutes; the file still lands. Do not send it again.
4. `illy_check`, read every letter against the data, then `illy_verdict`.
5. Save a JPEG beside the PNG (quality 92) and rebuild `rax-io-illy.pdf`.

## Open work

- The Screen module's monitor shows an invented plaza. Redraw it from a real
  capture (`figures/capture.mjs`).
- On foot: the runner's back foot and the lander's hand touch the frame edge.
- The space bar's label is on both keyboard halves.
- `rax-io-illy.pdf` has no Aesthetic Eye review yet.
- The cards are vector only and still follow the older single poster.
- Trampoline, wings and chalk have no `$code` render. Wings have no `$code` at all.
- Each object's verbs are spread across the client, match, footwork and view
  code. A per-object verb list (as The Sims does it) would let these sheets be generated.
- `rax/client.mjs` still shows the stale office hint `LT / RT punch`.
