// Bake one uploaded rax film take (rax-film.mjs) in a process of its own, so the oven stays responsive.
//   node rax-film-worker.mjs <take dir> <out.mp4> <fps> <WxH>
import { bakeTake } from './rax-replay/film-frame.mjs';

const [take, out, fps, size] = process.argv.slice(2);
await bakeTake(take, { out, fps: Number(fps), size: size.split('x').map(Number) });
