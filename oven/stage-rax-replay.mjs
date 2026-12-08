// Materialize rax's replay renderer for the Node render workers
// (rax-render-worker.mjs, rax-film-worker.mjs): the entry modules and every
// module they import, copied flat into one folder. The browser's alias
// `/rax/engine/` (xbox/live) becomes `engine/`, and a module from outside
// rax is copied in beside the rest under `ext/`, its importer pointed there.
//   node oven/stage-rax-replay.mjs <dest>
import { readFileSync, writeFileSync, mkdirSync } from 'node:fs';
import { dirname, join, normalize, relative } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = join(dirname(fileURLToPath(import.meta.url)), '..');
const dest = process.argv[2];
if (!dest) { console.error('usage: stage-rax-replay.mjs <dest>'); process.exit(2); }
const ENTRIES = ['rax/demo-camera.mjs', 'rax/reel-format.mjs', 'rax/film-frame.mjs'];
const IMPORT = /((?:^|\n)\s*(?:import|export)[^'"\n;]*?from\s*|import\(\s*)(['"])(\.{1,2}\/[^'"]+)\2/g;
// Where a repo file goes in the stage.
const placed = (file) => file.startsWith('rax/engine/') ? join('engine', file.slice('rax/engine/'.length))
  : file.startsWith('rax/') ? file.slice(4) : join('ext', file);
// Where a staged path's file really is (the engine alias is xbox/live).
const source = (file) => file.startsWith('rax/engine/') ? join('xbox/live', file.slice('rax/engine/'.length)) : file;
const seen = new Set(), queue = [...ENTRIES];
while (queue.length) {
  const file = queue.pop();
  if (seen.has(file)) continue;
  seen.add(file);
  let text = readFileSync(join(root, source(file)), 'utf8');
  text = text.replace(IMPORT, (all, head, quote, spec) => {
    const [path, query = ''] = spec.split('?');
    const target = normalize(join(dirname(file), path));
    queue.push(target);
    let to = relative(dirname(placed(file)), placed(target));
    if (!to.startsWith('.')) to = './' + to;
    return `${head}${quote}${to}${query ? '?' + query : ''}${quote}`;
  });
  const out = join(dest, placed(file));
  mkdirSync(dirname(out), { recursive: true });
  writeFileSync(out, text);
}
console.log(`staged ${seen.size} modules → ${dest}`);
