# AC Sound

[Paper](https://papers.aesthetic.computer/ac-sound-26-arxiv.pdf) · [Source](ac-sound.tex) · [Feature map](../../pop/README.md) · [Measurements](measurements.json) · [Opening scores](opening.json) · [References](references.bib)

This working draft uses the 15 December 2026 checkout at `7f66545882` plus local work. The local Rax-to-pop adapter, the Rax arrangement of *gunrunmicro*, the stem mapper and some composition materials were present in the worktree. A checkout of the base revision alone does not reproduce those additions. The measurement records include SHA-256 digests of the primary inputs. No account, voice recording, room recording, session transcript or private master is in the source bundle.

## Repeating the comparisons

Use the repository’s Node dependencies and a locally installed Chrome. Run from the repository root.

```sh
node papers/arxiv-ac-sound/measure.mjs --verify
node papers/arxiv-ac-sound/opening.mjs --replay > /tmp/ac-opening.json
diff -u papers/arxiv-ac-sound/opening.json /tmp/ac-opening.json
node pop/bin/feature-map.mjs
```

Open `pop/out/ac-sound/index.html`. Choose **First score** and **Rewrite**. Both excerpts use one marimba in place of the low bell and chimes, one level setting for the pair and the same greeting on the grid. The map plays the saved parts even when the arranger has changed. The full track uses other instruments, dynamics and timing.

- [measure.mjs](measure.mjs) with `--verify` compares the scores, controls and catalogue to the measurements. It sings all four lines in Chrome, checks the converted audio against the stored studio hashes and repeats the pixel test. To make fresh exports as well, run it without `--verify` in a studio checkout with `pop/raxsfx`. That run limits a temporary copy of the baker to the four lines and leaves the studio cache untouched.
- A headless browser uses the actual Rax module, dedicated worker and AesthetiVox WebAssembly binary. Playwright fulfills requests locally from four files. The test captures buffers at creation, applies the file exporter’s rate, gain and quantization to the browser data and compares every signed 16-bit position. The negative control delays the converted copy by one sample with a zero at the beginning and drops the final sample. Browser versions and math libraries can affect results.
- The same WAV, divided by 32,768, passes through the RGB encoder. One decode receives the original channel length. The other uses the generic painting path. The padding test runs in memory. The listening map omits all padded samples.
- For *Marimbaba*, the parser compares ordered pitch lists and beat weights in the source and two Strudel pattern literals. It never executes the remote live-coding environment. For *Note(s)pat(ial)*, it compares complete JSON event rows within lanes as multisets. Duplicates count. An edit can produce a row on both sides of the difference.
- The score with the `gm128-fx-kick` suffix matches the [September stress report](../../fedac/native/docs/performance/orchestral-stress-2026-09-24.md) in duration, program count, lane count and event count. The report does not authenticate the file by hash. The [studio script](../../pop/notespatial/bin/release-score.mjs) explicitly selects the unsuffixed score.
- [opening.mjs](opening.mjs) with `--replay` rebuilds the four bars from the first score’s low bell, the sung entrance and the [published hook](../../pop/gundrum/bin/gunrunmicro.mjs). It checks the two bell parts against the saved rewrite. Step 3 is beat two. The original six cues and the original report and arranger hashes come from the snapshot. Add `--studio` to run the local `gunrunmicro-rax.mjs` instead and record its current digest. Without `--replay`, the script also needs the original `pop/gundrum/out/gunrunmicro-edit-rax.json`. A later edit can reuse that filename.
- Both arrangements precede the C and JavaScript renderers. No audio test here compares their performance. The [studio room](../../pop/notespatial/bin/release.sh) and [browser interface](../../system/public/aesthetic.computer/lib/sound/ui-hrtf.mjs) both use KEMAR measurements. The spatial and Clock tests examine event lists, without timing a hardware speaker.

## Figures

Run [measure.mjs](measure.mjs) with `--wave` to emit [the waveform](figures/hello.tex) as two-millisecond extrema, or `--bitmap` to emit [the encoded greeting](figures/hello.png) as a PNG. With `--drawings` it writes [beat 12](figures/marimbagraph-12.png) and [beat 72](figures/marimbagraph-72.png) into the current directory using the [studio drawing functions](../../pop/marimba/bin/render-whistlegraph.mjs). Run that mode from an empty directory using an absolute script path. The first panel in the paper crops only the blank page around the crescent and cap.

The PDF’s source attachment contains text, diagram sources and measurements. The repository also holds the scripts, images, house styles and font references used to build the paper.

## Sources consulted

The [public Research Platter](https://papers.aesthetic.computer/platter.html) and its local index, the [Sleuth registry](../sleuth/sources.json), composition (local), [rhythm](../rhythm-platter/sources.json), [bass](../bass-platter/sources.json), [chamber](../chamber-platter/), [laptop](../laptop-platter/sources.json) and [Whistlegraph](../whistlegraph-platter/README.md) shelves informed the selection. Earlier papers and their bibliographies included [notepat](../arxiv-notepat/), [folk songs](../arxiv-folk-songs/), [Whistlegraph](../arxiv-whistlegraph/), [sampling](../arxiv-sampling/), [latency](../arxiv-latency/), [PLOrk](../arxiv-plork/), [laptop performance](../arxiv-laptop-performance/), [study protocols](../arxiv-laptop-protocols/) and [Loner](../arxiv-loner-arrangement-critique/). The [ICLC proposal](../iclc-2027-notespatial/proposal.tex) provides performance context. [AC Musicking](../../pop/MUSICKING.md), the [ledger](../../pop/RELEASES.md) and [public projection code](../../pop/bin/publish-release-records.mjs) distinguish arrangements, private listening and public tracks.

The [watch illustration](figures/cover.png) was made with the built-in image generator from the [cover prompt](figures/cover-prompt.txt). It is an illustration of the singing wrist cue. All diagrams and numerical examples come from code and scores.
