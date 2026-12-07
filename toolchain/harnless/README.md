# harnless

A harness to harm the site less. It surfs every AC piece in production in
headless Chrome and writes down what each one did: errors (page and disk
worker), whether it booted and painted, where it ended up, time to first paint.
Each piece runs once per mode, so a runtime change reads as a comparison, and a
piece that fails both ways is not news.

Run it on **poorslice**, never on a laptop someone is using.

```sh
# on poorslice: AC_ROOT is a checkout with puppeteer in node_modules
ls system/public/aesthetic.computer/disks/*.mjs | xargs -n1 basename | sed 's/\.mjs$//' > pieces.txt   # (on a current checkout)
AC_ROOT=/Users/aesthetic/aesthetic-computer node harnless.mjs run --list pieces.txt --out full.jsonl --jobs 4
node harnless.mjs diff full.jsonl
```

- `--only a,b` runs just those pieces; `--jobs N` (default 4) is how many at once.
- `--modes on,off` (default) are the piece-factory modes (`localStorage["ac-piece-factory"]`).
  Add a mode in `MODES` to compare something else.
- `--revisit N` opens one page at the prompt and enters each piece N times by
  typing it, the way a person flips between pieces. Only a second visit in the
  same disk worker reuses what the first loaded, so a cold-boot sweep never
  tests that. `--watch REGEX` keeps matching console lines per visit, for
  pieces that log a random pick (`--only ff --revisit 4 --watch "Sculpture No"`).
- A run appends JSONL and skips rows already there, so a stopped run resumes.
- `HARNLESS_ORIGIN` points it somewhere other than `https://aesthetic.computer`.

It is gentle: a few pieces at a time, one fresh browser context per piece (AC's
service worker caches modules), one tap and one key per piece, nothing that
posts, buys or signs in.

`diff` lists the pieces that look different in the second mode (new errors,
stopped painting, a different end address once random numbers are ignored),
the pieces that fell back from the piece factory, and the ones that paint in
neither mode.

## 2026-12-06: the piece factory

All 548 pieces, factory on and off: 19 minutes with 4 jobs. No piece got worse.
Five fell back to the old load (`icon melody oldwand plot tracker`); all five
fail the same way without the factory. 52 paint in neither mode (they need
params, sign-in or hardware). Revisits: `ff`, `hw` and `hell_-world` pick a new
random flower or address on every visit with the factory on.

Bugs it found that predate the factory: `textfence` (`reading 'commands'` in
paint), and the geckos client throwing `reading 'close'` when a piece that
never connected is left (`dep/geckos.io-client.3.0.2.min.js`).
