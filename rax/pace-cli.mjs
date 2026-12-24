// Summarize the current /stalls rings without printing session identifiers.
import { RENDER_SECTIONS, SNOW_KEYS, framePaceRow, stallRow } from './stalls.mjs';

const round = n => Math.round(100 * n) / 100;
function median(sorted) {
  const mid = Math.floor(sorted.length / 2);
  return sorted.length % 2 ? sorted[mid] : round((sorted[mid - 1] + sorted[mid]) / 2);
}

function costs(rows) {
  const timed = rows.filter(r => r.draws);
  const draws = timed.reduce((n, r) => n + r.draws, 0);
  const mean = get => round(timed.reduce((n, r) => n + r.draws * get(r), 0) / draws);
  if (!draws) return {samples: rows.length, draws};
  const summary = {samples: rows.length, draws,
    renderMs: mean(r => r.renderMs),
    sectionMs: Object.fromEntries(RENDER_SECTIONS.map(key => [key, mean(r => r.sectionMs[key])])),
    ...(timed.every(r => r.triangles !== undefined) && {triangles: mean(r => r.triangles)}),
  };
  // An interval peak is a single observation regardless of its draw count.
  for (const key of ['gpuMaxMs', 'presentMaxMs', 'workMaxMs', 'renderMaxMs']) {
    const peaks = timed.map(r => r[key]).filter(Number.isFinite).sort((a, b) => a - b);
    if (peaks.length) summary[key] = {samples: peaks.length, median: median(peaks), max: peaks.at(-1)};
  }
  // (The usual longest frame of each section: the one that grows when a refresh is dropped.)
  const peaked = timed.filter(r => r.sectionMaxMs);
  if (peaked.length) summary.sectionMaxMs = Object.fromEntries(RENDER_SECTIONS.map(key =>
    [key, median(peaked.map(r => r.sectionMaxMs[key]).sort((a, b) => a - b))]));
  return summary;
}

// The dropped refreshes of every interval that listed them: what they were, what ran before them, and how far apart they came.
function late(rows) {
  const slow = rows.map(r => r.slow).filter(Boolean);
  if (!slow.length) return;
  const sum = key => slow.reduce((n, s) => n + s[key], 0), frames = sum('frames');
  const mean = key => round(slow.reduce((n, s) => n + s.frames * (s[key] || 0), 0) / frames);
  const every = slow.map(s => s.everyMs).filter(Number.isFinite).sort((a, b) => a - b);
  return {samples: slow.length, frames, render: sum('render'), step: sum('step'), socket: sum('socket'), starved: sum('starved'),
    workMs: mean('workMs'), renderMs: mean('renderMs'), messageMs: mean('messageMs'), waitMs: mean('waitMs'),
    ...(every.length && {everyMs: median(every)})};
}

// ❄️ What the holiday snow cost those pages: the usual and the worst of each number (snow-sim.mjs SnowTally).
function snowed(rows) {
  const snow = rows.map(r => r.snow).filter(Boolean);
  if (!snow.length) return;
  const list = key => snow.map(s => s[key]).filter(Number.isFinite).sort((a, b) => a - b);
  return {samples: snow.length, ...Object.fromEntries(SNOW_KEYS.map(key => [key, list(key)]).filter(([, v]) => v.length).map(([key, v]) => [key, {median: median(v), max: v.at(-1)}]))};
}

export function summarizePace({framePace = [], stalls = []}) {
  const previous = new Map(), groups = new Map();
  for (const raw of framePace) {
    const row = raw && framePaceRow(raw);
    if (!row) continue;
    const key = row.backend || 'unknown';
    if (!groups.has(key)) groups.set(key, {rows: [], watchedMs: 0, below60Ms: 0});
    const group = groups.get(key);
    group.rows.push(row);
    // A page's counters may predate the ring or outlive a connection.
    // Only subtract consecutive samples on the same connection and renderer.
    if (!raw.session) continue;
    const last = previous.get(raw.session);
    previous.set(raw.session, row);
    if (!last || last.backend !== row.backend) continue;
    const watched = row.watchedMs - last.watchedMs, slow = row.below60Ms - last.below60Ms;
    if (watched > 0 && slow >= 0 && slow <= watched + 1) {
      group.watchedMs += watched;
      group.below60Ms += Math.min(watched, slow);
    }
  }
  const renderers = {};
  for (const [name, {rows, watchedMs, below60Ms}] of groups) {
    const fps = rows.map(r => r.fps).sort((a, b) => a - b);
    const dropped = late(rows);
    renderers[name] = {samples: rows.length, minFps: fps[0], medianFps: median(fps), watchedMs, below60Ms,
      ...(dropped && {late: dropped}),
      ...(snowed(rows) && {snow: snowed(rows)}),
      low: costs(rows.filter(r => r.fps < 55)),
      near: costs(rows.filter(r => r.fps >= 55 && r.fps < 60)),
      steady: costs(rows.filter(r => r.fps >= 60))};
  }
  // The stall ring has its own retention window. An older client with no
  // renderer label can dominate the total even if current GPU pace is good.
  const stallsByRenderer = {};
  for (const raw of stalls) {
    const row = stallRow(raw);
    if (!row || typeof row.cause !== 'string') continue;
    const counts = stallsByRenderer[row.backend || 'unknown'] ??= {};
    const cause = row.cause.startsWith('socket:') ? 'socket' : row.cause;
    counts[cause] = (counts[cause] || 0) + 1;
  }
  return {renderers, stallsByRenderer};
}

if (import.meta.main) {
  const url = process.env.RAX_PACE_URL || 'https://aesthetic.computer/rax/stalls';
  const response = await fetch(url, {cache: 'no-store', signal: AbortSignal.timeout(15000)});
  if (!response.ok) throw new Error('Rax stalls returned HTTP ' + response.status);
  const report = summarizePace(await response.json());
  if (process.argv.includes('--json')) console.log(JSON.stringify(report, null, 2));
  else {
    if (!Object.keys(report.renderers).length) console.log('No frame pace samples in the current history.');
    for (const [backend, row] of Object.entries(report.renderers)) {
      console.log(backend, row.samples, 'samples · FPS min', row.minFps, 'median', row.medianFps);
      if (row.watchedMs) console.log(round(row.below60Ms / 1000), 'of', round(row.watchedMs / 1000), 'watched seconds below 60 FPS');
      const table = {};
      for (const [band, values] of [['<55 FPS', row.low], ['55–59 FPS', row.near], ['60+ FPS', row.steady]]) {
        const {samples, draws, renderMs, sectionMs, triangles, gpuMaxMs, presentMaxMs, workMaxMs, renderMaxMs, sectionMaxMs} = values;
        const metrics = {samples, draws, renderMs, ...sectionMs, triangles,
          medianGpuPeakMs: gpuMaxMs?.median, medianPresentPeakMs: presentMaxMs?.median,
          medianWorkPeakMs: workMaxMs?.median, medianRenderPeakMs: renderMaxMs?.median,
          ...(sectionMaxMs && Object.fromEntries(Object.entries(sectionMaxMs).map(([key, ms]) => [key + ' peak', ms])))};
        for (const [key, value] of Object.entries(metrics)) {
          if (value !== undefined) (table[key] ??= {})[band] = value;
        }
      }
      console.table(table);
      if (row.late) {
        console.log('Dropped refreshes (frames over 25 ms apart), by what ran before them');
        console.table([row.late]);
      }
      if (row.snow) {
        const {samples, ...numbers} = row.snow;
        console.log('Snow,', samples, 'samples: the card (sim, the whole world), the page (cpu), and what was worked');
        console.table(numbers);
      }
    }
    if (Object.keys(report.stallsByRenderer).length) {
      console.log('Stall reports by renderer');
      console.table(report.stallsByRenderer);
    }
  }
}
