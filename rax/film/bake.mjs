// 🍞 Bake a take: a film's recording (`shoot.mjs --record`, export/recorder.mjs)
// drawn again offline, frame by frame, by rax's own software renderer
// (scene-canvas.mjs through project.mjs, as the oven draws a death reel), at a
// steady rate whatever rate the camera page managed while it recorded. Each
// output frame shows the recorded frame that was up at its moment (by the
// page's clock, `t`), so a take recorded at 17 frames a second on a machine
// with no GPU still comes out a smooth-timed 30 or 60.
//
//   node rax/film/bake.mjs <take.raxrec> [--fps 30] [--size 1280x720] [--out take.mp4]
//
// The drawing alone is rax/film-frame.mjs, which the oven's worker uses too.
import { join } from 'node:path';
import { execFileSync } from 'node:child_process';
import { tmpdir } from 'node:os';
import { fileURLToPath, pathToFileURL } from 'node:url';

// The renderer staged as the oven has it (oven/stage-rax-replay.sh: rax's modules beside the engine, flat), so a bake here draws what the oven's draws.
async function stagedFrame() {
  const dir = join(tmpdir(), 'rax-film-bake');
  execFileSync('bash', [fileURLToPath(new URL('../../oven/stage-rax-replay.sh', import.meta.url)), dir]);
  return import(pathToFileURL(join(dir, 'film-frame.mjs')).href);
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const [take, ...flags] = process.argv.slice(2);
  if (!take) { console.error('usage: bake.mjs <take.raxrec> [--fps 30] [--size 1280x720] [--out take.mp4]'); process.exit(2); }
  const opt = (name) => { const i = flags.indexOf(name); return i >= 0 ? flags[i + 1] : undefined; };
  stagedFrame().then(({ bakeTake }) => bakeTake(take.replace(/\/$/, ''), {
    fps: Number(opt('--fps') || 30),
    size: (opt('--size') || '1280x720').split('x').map(Number),
    ...(opt('--out') ? { out: opt('--out') } : {}),
  })).catch((error) => { console.error(error.message); process.exit(1); });
}
