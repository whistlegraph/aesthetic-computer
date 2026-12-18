// Build and Banner, recovered from the Construct sheets of the same names.
// They are together because they are the same idea twice: something walks and
// leaves a trail behind it, so both accumulate into a layer rather than being
// redrawn from the frame number. Constants read out of the compiled expression
// table (toolchain/nopaint/expressions.mjs).

import { canvasFor, seededStream } from "./nopaint-canvas.mjs";

const frozen = (value) => Object.freeze(value);
const choose = (random, values) => values[Math.floor(random() * values.length)];
const between = (random, [low, high]) => low + random() * (high - low);

export const BUILD = frozen({
  canvas: 256,
  blockSizes: frozen([4, 8, 16, 32, 64, 128]),
  opacity: frozen([50, 100]),          // random(50, 100)
  // The "Draw" timer is one-shot and re-armed with a delay chosen by brick
  // size, so a big brick is laid slowly. Indexed against blockSizes.
  stepSeconds: frozen([.1, .2, .3, .4, .5, .7]),
  // Only the heavy bricks are audible; each pair is a 50/50 choose(0, 1).
  cueFloor: 32,
  cues: frozen({
    theme: "build - builder's beat",
    scrape: "build - brick scrape",
    click: "build - brick click",
    clop: "build - brick clop",
    blowDown: "build - blow down",
  }),
  cueVolume: frozen([-20, -10]),       // -20 + random(0,10) and -10 + random(0,10)
  cueRate: frozen([.9, 1.1]),          // 1 + random(-.1, .1)
});

export const BANNER = frozen({
  canvas: 256,
  sizes: frozen([4, 8, 16]),           // choose(4, 8, 16)
  speeds: frozen([1, 2, 3, 4]),        // choose(1, 2, 3, 4)
  depths: frozen([1, 2, 5]),           // choose(1, 2, 5)
  turns: frozen([-45, 45, -15, 15]),   // choose(-45, 45, -15, 15)
  drawSeconds: .1,                     // Timer "Draw"
  turnSeconds: .1,                     // Timer "Turn"
  // hslaToRgba(random(1), random(.2,.6), random(.1,.5), 1) and
  // hslaToRgba(random(1), random(.7,1), random(.5,.95), 1)
  dark: frozen({ saturation: frozen([.2, .6]), lightness: frozen([.1, .5]) }),
  light: frozen({ saturation: frozen([.7, 1]), lightness: frozen([.5, .95]) }),
  cue: "banner - theme",
  cueTag: "Zipper",
  cueRate: (speed) => .9 + speed / 4 * .2,
  cueVolume: (size) => -5 - (10 - size / 16 * 10),
});

function hslaToRgba(hue, saturation, lightness) {
  const chroma = (1 - Math.abs(2 * lightness - 1)) * saturation;
  const sector = ((hue % 1) + 1) % 1 * 6;
  const second = chroma * (1 - Math.abs(sector % 2 - 1));
  const [r, g, b] = [[chroma, second, 0], [second, chroma, 0], [0, chroma, second],
    [0, second, chroma], [second, 0, chroma], [chroma, 0, second]][Math.floor(sector) % 6];
  const base = lightness - chroma / 2;
  return frozen([r, g, b].map((channel) => Math.round((channel + base) * 255)));
}

export const buildProposal = frozen({
  version: 1,
  slug: "build",
  label: "Build",
  compatible: true,
  source: frozen({ ...BUILD, actionSheet: "Build", renderFunction: "BuildStep",
    grid: "blockIndexMax = 256 / blockSize - 1",
    // BuildStep is the whole brush. For each of the four neighbours it asks
    // whether that tile is still `tileToCheck` — the untouched colour — and
    // only offers it as a candidate if so, then picks one at random. The
    // builder therefore never crosses its own work: it is a self-avoiding
    // walk that fills the painting and gets boxed in, which is what the
    // blow-down cue is for.
    walk: "self-avoiding: a neighbour is a candidate only while it still reads tileToCheck",
    reconstructed: frozen(["the builder sprite", "what follows a blow-down"]) }),
  generate({ random, width, height, base }) {
    const index = Math.floor(random() * BUILD.blockSizes.length);
    const blockSize = BUILD.blockSizes[index];
    const scale = Math.min(width, height) / BUILD.canvas;
    const opacity = Math.round(between(random, BUILD.opacity));
    const block = Math.max(1, blockSize * scale);
    const seed = Math.floor(random() * 0xffffffff);
    const columns = Math.max(1, Math.ceil(width / block));
    const rows = Math.max(1, Math.ceil(height / block));
    // Keep the first brick on paper when nudging the accumulated layer.
    const start = seededStream(seed);
    const x = Math.min(width - 1, Math.floor((Math.floor(start() * columns) + .5) * block));
    const y = Math.min(height - 1, Math.floor((Math.floor(start() * rows) + .5) * block));
    return frozen({ ...base, kind: "build",
      seed, x, y,
      blockSize, opacity, scale, block,
      stepSeconds: BUILD.stepSeconds[index],
      audible: blockSize >= BUILD.cueFloor,
      columns, rows,
      color: hslaToRgba(random(), random(), random()),
      width, height,
      brush: frozen({ slug: "build", params: frozen([String(blockSize)]),
        colon: frozen([]),
        parameters: frozen({ blockSize, opacity,
          blockIndexMax: BUILD.canvas / blockSize - 1,
          stepSeconds: BUILD.stepSeconds[index],
          cue: BUILD.cues.theme,
          cues: blockSize >= BUILD.cueFloor
            ? frozen([BUILD.cues.scrape, BUILD.cues.blowDown,
              BUILD.cues.click, BUILD.cues.clop])
            : frozen([]) }) }) });
  },
  render({ paste }, score, tick) {
    const state = canvasFor(score, (canvas, held) => {
      held.random = seededStream(score.seed);
      held.built = new Uint8Array(score.columns * score.rows);
      held.column = Math.floor(held.random() * score.columns);
      held.row = Math.floor(held.random() * score.rows);
      held.stuck = false;
    }, tick);
    // The builder lays its first brick on the first frame, not a beat later.
    const due = 1 + Math.floor(tick / 60 / score.stepSeconds);
    while (state.placed < due && !state.stuck) {
      state.placed += 1;
      state.built[state.row * score.columns + state.column] = 1;
      state.canvas.box(state.column * score.block, state.row * score.block,
        score.block, score.block,
        [...score.color, Math.round(score.opacity / 100 * 255)]);
      // Right, Left, Up, Down — offered only while still untouched.
      const candidates = [];
      if (state.column < score.columns - 1
        && !state.built[state.row * score.columns + state.column + 1]) candidates.push([1, 0]);
      if (state.column > 0
        && !state.built[state.row * score.columns + state.column - 1]) candidates.push([-1, 0]);
      if (state.row > 0
        && !state.built[(state.row - 1) * score.columns + state.column]) candidates.push([0, -1]);
      if (state.row < score.rows - 1
        && !state.built[(state.row + 1) * score.columns + state.column]) candidates.push([0, 1]);
      if (!candidates.length) { state.stuck = true; break; }
      const [dx, dy] = candidates[Math.floor(state.random() * candidates.length)];
      state.column += dx;
      state.row += dy;
    }
    paste(state.canvas, 0, 0);
  },
});

export const bannerProposal = frozen({
  version: 1,
  slug: "banner",
  label: "Banner",
  compatible: true,
  source: frozen({ ...BANNER, actionSheet: "Banner",
    imagePoints: frozen(["BaseLeft", "BaseRight", "TopLeft", "TopRight",
      "BottomLeft", "BottomRight"]),
    reconstructed: frozen(["the ribbon's quad geometry", "the advance per step"]) }),
  generate({ random, width, height, base }) {
    const size = choose(random, BANNER.sizes);
    const speed = choose(random, BANNER.speeds);
    const depth = choose(random, BANNER.depths);
    const scale = Math.min(width, height) / BANNER.canvas;
    return frozen({ ...base, kind: "banner",
      seed: Math.floor(random() * 0xffffffff),
      size, speed, depth, scale,
      band: Math.max(2, size * 2 * scale),
      startAngle: Math.floor(random() * 360),
      dark: hslaToRgba(random(), between(random, BANNER.dark.saturation),
        between(random, BANNER.dark.lightness)),
      light: hslaToRgba(random(), between(random, BANNER.light.saturation),
        between(random, BANNER.light.lightness)),
      x: Math.floor(random() * width), y: Math.floor(random() * height),
      width, height,
      brush: frozen({ slug: "banner",
        params: frozen([String(size), String(speed)]),
        colon: frozen([]),
        parameters: frozen({ size, speed, depth, cue: BANNER.cue,
          cueRate: BANNER.cueRate(speed), cueVolume: BANNER.cueVolume(size) }) }) });
  },
  render({ paste }, score, tick) {
    const state = canvasFor(score, (canvas, held) => {
      held.random = seededStream(score.seed);
      held.angle = score.startAngle;
      held.target = score.startAngle;
      held.x = score.x;
      held.y = score.y;
    }, tick);
    const due = 1 + Math.floor(tick / 60 / BANNER.drawSeconds);
    const steps = Math.min(due, 600);
    while (state.placed < steps) {
      state.placed += 1;
      // Draw and Turn share a tenth-second beat, so every laid segment also
      // turns by one of choose(-45, 45, -15, 15). The banner is a ribbon of
      // width `band` between successive cross-sections — its six image points
      // are BaseLeft/BaseRight and the two corners at each end — so lay a quad
      // rather than a loose square, or it reads as confetti.
      const radians = state.angle * Math.PI / 180;
      const from = { x: state.x, y: state.y };
      // The sheet gives speed and depth but not a distance — speed feeds the
      // theme's playback rate, and depth reads as a layer count. Advancing by
      // the band width is what keeps the ribbon a ribbon instead of a row of
      // loose squares, so that is the reconstructed part.
      const advance = score.band;
      state.x += Math.cos(radians) * advance;
      state.y += Math.sin(radians) * advance;
      const across = radians + Math.PI / 2;
      const half = score.band / 2;
      const dx = Math.cos(across) * half;
      const dy = Math.sin(across) * half;
      state.canvas.poly([
        [from.x + dx, from.y + dy], [from.x - dx, from.y - dy],
        [state.x - dx, state.y - dy], [state.x + dx, state.y + dy],
      ], state.placed % 2 ? score.dark : score.light);
      // turnAngle is a target the banner rotates toward, not a per-step snap:
      // snapping ±45° every tenth of a second makes a scribble, not a banner.
      if (state.placed % 8 === 0) state.target = state.angle + choose(state.random, BANNER.turns);
      const toward = ((state.target - state.angle + 540) % 360) - 180;
      state.angle += Math.sign(toward) * Math.min(Math.abs(toward), 6);
    }
    paste(state.canvas, 0, 0);
  },
});
