# KidLisp in Rattle

```sh
node kidlisp/rattle/run.mjs --source '(/ 10 0 2)'
node --test tests/kidlisp-rattle.test.mjs
```

These commands need only Node. The first shows the generated Rattle function
and its contract. The second checks the generator, protocol, reference results
and failure handling.

## Compile and run

Use a dedicated Linux environment with Node 24, Bazelisk as `bazel`, and a
[bootstrapped Rattle checkout](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/README.md#building-from-source)
at `3237c1496bb7566637d2bacf51c67d8c984d4e56`. The target is x86-64 Linux
with AVX2. Run from the Aesthetic Computer repository root.

```sh
export RATTLE_ROOT=/path/to/anthropics-rattle/rattle
export ANTT="$RATTLE_ROOT/build/cargo/release/antt"
node kidlisp/rattle/check-spec.mjs
node kidlisp/rattle/run.mjs '(/ 10 0 2)'    # 5
node kidlisp/rattle/run.mjs --check
node kidlisp/rattle/run.mjs --ray
node kidlisp/rattle/run.mjs --ray --png > ray.png
```

The first build checks the logic and standard library. The runner creates a
temporary package under `$RATTLE_ROOT/build` and removes it after each build.
Bazel can reuse work when only the numbers change. The runner requires a
successful build and compares the binary with its `.verdict` before executing
it. Keep the checkout and Bazel cache private to the builder.

## What gets checked

The generator walks the parsed tree to write an AnTT contract. Separately,
it lowers the unfolded `numeric-v1` plan to straight-line Rattle. Each number
becomes a binary64 argument. For `(/ 10 0 2)`, the generated function has to
satisfy `over (over x0 x1) x2` for all three inputs. [The spec](crate/specs/Lib.antt)
also proves that either sign of zero leaves every division accumulator
unchanged, that the example evaluates to five, and that a zero divisor gives
positive zero for remainder. Two more proofs check rounding at ±0.5.

- `check-spec.mjs` runs AnTT on the specification, then changes its zero rule
  in a temporary copy and requires both division proofs to fail.
- `--check` compares 19 expression shapes over 12,288 inputs with the KidLisp
  interpreter, numeric plan and Wasm. It distinguishes the signs of zero and
  treats NaNs as equal. It also changes the Rattle implementation while keeping
  the contract intact and requires rejection at the zero-divisor branch.
- `--ray` compiles [the ray/sphere kernel](../benchmarks/ray-sphere.lisp).
  JavaScript records the calls for one frame, runs them through the executable
  in a batch, then replays the scene using those answers. It checks every input,
  result and RGBA byte. The terminal view is 64 × 36 and the PNG is 96 × 54.

The CLI accepts one numeric expression with `+`, `-`, `*` or `mul`, `/`,
`%` or `mod`, `floor`, `ceil` and `round`. Limits are 4,096 characters,
16 nesting levels, 64 nodes and 32 inputs. The JS API also accepts explicit
bindings. Each request is a one-byte function index followed by little-endian
binary64 values, first the bindings, then the literals in source order.
Each answer is one little-endian binary64 value.

The arithmetic proofs cover individual generated functions under
[Rattle's assumptions](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/docs/THREAT_MODEL.md).
The JS parser, translation, byte protocol, renderer and correspondence with
the interpreter are tested separately. This experiment runs outside the
shipping KidLisp runtime.

## The Bowl videotramp

The live mat starts with the [pinned $roz program](../../rax/roz-wallpaper.mjs) at
128 × 128. Each spin or zoom reads a source pixel for each destination.
After spin then zoom, pixel `i` reads `spin[zoom[i]]`. Rattle builds a table
for each whole spin step. The [AnTT proof](roz/crate/specs/Lib.antt) shows
how to compute the whole feedback update in one pass. For destination `i`,
look up `j = spin[zoom[scroll(i)]]`. Read the old pixel and draw the line at
`j`, apply contrast, then draw the circle at `i`. This works for arbitrary
pixel values, marks and color adjustments. A skipped effect is the identity.
The [Rattle code](roz/crate/src/main.rt) checks the indexing conditions and
implements the table lookup. The spec check rejects both reversed lookups
and drawing the line at the destination.

The [compute shader](../graph/roz-graph.wgsl) uses that order in the
`feedback` entry point. Passing the four combined maps to
`createRozTextureGPU` selects this path. It validates every address against
the local rasterizer and accepts only the pinned drawing order at 128 × 128.
Each update writes 48 bytes of controls and swaps the two feedback buffers.
The original node-by-node graph is the comparison path.

The feedback buffer and the picture shown on the mat have different alpha
rules. The mat pastes that buffer over its opaque first-line gradient.
For a source byte `s`, background byte `b` and alpha byte `a`, zero alpha
returns `b`. Otherwise the reference returns
`((a + 1) * s + (255 - a) * b) >> 8`. Rattle checks the integer arithmetic
and the output byte bound. The texture shader implements the same rule in
a separate render pass so the gradient never enters the next feedback step.
Browser comparisons check the actual WGSL, table contents and presentation.

Run the first command on a machine with the AC checkout. Run the second on
the Rattle builder. The last two need the checkout, Chrome with hardware
WebGPU, and the repository's browser test dependencies.

```sh
node kidlisp/rattle/roz/bench.mjs --input > tables.bin
node kidlisp/rattle/run.mjs --roz < tables.bin > fused.bin
node kidlisp/rattle/roz/bench.mjs fused.bin
node kidlisp/rattle/roz/bench.mjs fused.bin --bowl tramp.png
```

The builder receives five tables of 16,384 little-endian u32 indices, first
zoom then spin −2, −1, +1, +2. It emits the four combined tables in that
order. The browser tests also accept `--js` in place of `fused.bin` for an
independent local run without the compiler. Set `CHROME_BIN` to override
the browser path. On a headless Linux GPU host prefix the browser commands
with `xvfb-run -a -s '-screen 0 1280x900x24'`.

- The graph test compares the CPU, original GPU feedback, single-pass feedback
  and pasted texture for 600 seeded updates. It moves between two layers and
  checks the surrounding pixels. It also exercises 270 combinations of spin,
  scroll, contrast and radius, then checks the shader against `graph.paste`
  for all 16,777,216 foreground, background and alpha byte triples. Where
  available, GPU timestamps span the first compute pass through the final
  paste for each update. Both paths replay the same commands on one device.
  The result is the median of eight 600-update batch averages per path after
  two warmups, alternating order and including quantized zero intervals.
- `--bowl` runs a temporary local Rax server and three isolated pages. It
  captures the actual resolved drawing calls for at least 600 texture
  updates, checks the final bytes against KidLisp, exercises a bounce and
  the pool cover, then times the CPU and GPU paths without readbacks.
  The samples measure main-thread stepping and submission after 15 warmups.
  Each timing page uses its own live random choices. If both submission slots
  are busy, the previous mat stays visible and KidLisp waits for the next
  texture tick. The report counts those ticks as `deferred`. The PNG path is
  optional.

### Rax release

The [Bowl loader](../../rax/texture-loaders.mjs) attaches the chosen kernel to
Rax's device and allocated layer. Only live `$roz:128` uses the Rattle tables.
The other [pinned scores](../../rax/videotramp.mjs) use a separate
[line kernel](../../rax/line-kernel.mjs) outside the Rattle proof. Each tick
writes one opaque ink and four packed coordinates per line. A dispatch stamps
the lines and a second updates the feedback. The result copies directly to
the mat's texture layer. A shader or setup failure restarts the picture on
the CPU. WebGL and Canvas use the ordinary KidLisp screen.

- `$berz` draws 100 lines with one ink. The lookup applies spin 1 then zoom
  1.05, rounding between effects. The display wipe resets the blur accumulator
  every frame, so blur 1 stays below the software renderer's threshold.
- `$bop` starts on purple and adds one line per frame. Blur 5 clamps at the
  edges and rounds once per axis. Tests check the integer weights against
  the Gaussian for every possible pair of neighbour differences.

After changing the `$roz` source, shaders or tables, rebuild the lazy module from
the Rattle output. The check independently reconstructs the tables in JS.
The browser test runs separate CPU and GPU interpreters on a common clock
and seed for 600 updates per score, compares each texture digest and checks
recovery from an invalidated GPU texture. The client test switches pieces
with the keyboard and checks that the commands stay local.

```sh
node kidlisp/rattle/roz/bake.mjs fused.bin
node kidlisp/rattle/roz/bake.mjs --check
node --test rax/test/roz-tramp.test.mjs rax/test/videotramp.test.mjs
node rax/test/roz-tramp-browser.mjs
node rax/test/videotramp-browser.mjs
RAX_TEST_GL=1 node rax/test/videotramp-browser.mjs
RAX_TEST_GPU=1 node rax/test/videotramp-browser.mjs
```
