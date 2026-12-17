// Bundle the lossless captures into one offline file. Keep the two runs
// independent so the reference directory can be moved or removed afterwards.
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';

// Use exactly the same RGB metric in the Node report and the offline viewer.
export function compareFrames(a, b, diff) {
  if (a.width !== b.width || a.height !== b.height) throw new Error('Frame dimensions differ');
  let changed = 0, over6 = 0, total = 0, max = 0;
  for (let i = 0; i < a.data.length; i += 4) {
    let delta = 0;
    for (let j = i; j < i + 3; j++) {
      const d = Math.abs(a.data[j] - b.data[j]);
      if (diff) diff.data[j] = Math.min(255, 8 * d);
      total += d;
      delta = Math.max(d, delta);
    }
    if (diff) diff.data[i + 3] = 255;
    if (delta) changed++;
    if (delta > 6) over6++;
    max = Math.max(max, delta);
  }
  const pixels = a.width * a.height;
  return {changed, over6, pixels, mae: +(total / (3 * pixels)).toFixed(5), max};
}

export async function writeFrameViewer(out, against, report, note) {
  const template = await readFile(new URL('frame-viewer.html', import.meta.url), 'utf8');
  const runs = [{folder: out, report}];
  if (against) {
    const previous = await readFile(join(against, 'frames.json'), 'utf8').catch(error => {
      if (error.code !== 'ENOENT') throw error;
    });
    runs.push({folder: against, report: previous && JSON.parse(previous)});
  }
  const scenes = {};
  for (const {name, count} of report.scenes) {
    const shots = [];
    for (const run of runs) {
      for (const backend of Object.keys(report.results[name])) {
        const png = await readFile(join(run.folder, name + '-' + backend + '.png'));
        const {width, height, timing} = run.report?.results?.[name]?.[backend] ?? {};
        shots.push({backend, reference: run.folder !== out, width, height, timing, image: png.toString('base64')});
      }
    }
    scenes[name] = {count, shots};
  }
  const data = JSON.stringify({scenes, note, viewport: report.viewport, chrome: report.chrome}).replaceAll('<', '\\u003c');
  await writeFile(join(out, 'index.html'), template
    .replace('/* comparison */', () => compareFrames.toString())
    .replace('<!--captures-->', () => data));
}
