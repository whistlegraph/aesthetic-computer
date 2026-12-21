// One frame history and panel for AC pieces, the prompt and Rax. Each
// painter supplies its own pixels or triangles and measures its own font.
const WIDE = 62, MID = 44, PAD = 2, HEAD = 10, ROW = 9;
const GOOD = 0x77dda2, WARN = 0xffcf69, BAD = 0xff8580, WELL = 0x1c2633;
const DIM = 0x8796a8, VALUE = 0xd9eef5, INK = 0x181818;
const frameInk = ms => ms <= 18 ? GOOD : ms <= 34 ? WARN : BAD;
const MAX_COLUMNS = 56;
const CHART_MARKS = (() => {
  const turn = rows => rows.map(r => [...r].reverse().join('')), flipped = rows => [...rows].reverse();
  const n = ['..#..', '.###.', '#.#.#', '..#..', '..#..'], e = ['..#..', '...#.', '#####', '...#.', '..#..'], ne = ['.####', '...##', '..#.#', '.#..#', '#....'];
  return {
    n, e, ne, s: flipped(n), w: turn(e), nw: turn(ne), se: flipped(ne), sw: turn(flipped(ne)),
    clock: ['.###.', '#.#.#', '#.##.', '#...#', '.###.'], grid: ['#.#.#', '.#.#.', '#.#.#', '.#.#.', '#.#.#'],
    tri: ['..#..', '..#..', '.#.#.', '.#.#.', '#####'], box: ['#####', '#...#', '#...#', '#...#', '#####'],
    echo: ['.#...', '####.', '.....', '.####', '...#.'], wave: ['.#...', '#.#..', '#.#.#', '..#.#', '...#.'],
    age: ['#####', '..#..', '#.#.#', '.###.', '..#..'], queue: ['#####', '.....', '.###.', '.....', '..#..'],
    fast: ['#.#..', '.#.#.', '..#.#', '.#.#.', '#.#..'], ground: ['..#..', '.###.', '..#..', '.#.#.', '#####'],
    air: ['..#..', '.###.', '..#..', '.#.#.', '.....'], hop: ['.###.', '#...#', '#...#', '.....', '#...#'],
    plus: ['..#..', '..#..', '#####', '..#..', '..#..'], bang: ['..#..', '..#..', '..#..', '.....', '..#..'],
    udp: ['#...#', '..#..', '#...#', '..#..', '#...#'], fix: ['..#..', '.....', '#.#.#', '.....', '..#..'], here: ['#####', '#...#', '#.#.#', '#...#', '#####'],
  };
})();
export const chartInk = new Map([['frame',0xb7d7ff],['link',0x84e0d6],['wire',0x9fd0ff],['page',0xf2c9a0],['motion',0xd3b4ff],['air',0xb8dba4],['stall',0xffc77e]]);

export function panelWidth(room) {
  return Math.max(0, Math.min(room >= 240 ? WIDE : MID, room));
}

// Fold lower groups into a row of pips with the worst reading, then
// omit groups where space runs out. Keep the headline above the controls.
export function fitFramePanel(groups, width, room, backend) {
  const shown = [];
  let height = HEAD;
  for (const group of groups) {
    if (!group.rows.length || height + ROW > room) continue;
    shown.push({ ...group, folded: true });
    height += ROW;
  }
  if (width >= 34 && shown.length === groups.length) {
    for (const group of shown) {
      const extra = (group.rows.length - 1) * ROW;
      if (height + extra > room) break;
      height += extra;
      group.folded = false;
    }
  }
  let y = HEAD;
  for (const group of shown) {
    group.y = y;
    y += group.folded ? ROW : group.rows.length * ROW;
  }
  return { width, height, shown, omitted: groups.length - shown.length, backend };
}

function drawPanel(frameChart, { box, text, measure, band }, fit) {
  const { width, height, backend, shown } = fit, fps = frameChart.fps;
  const names = width >= WIDE, bars = width >= 34, spark = width >= 30;
  if (band) {
    band(0, shown[0]?.y ?? height, chartInk.get('frame'));
    for (const [i, group] of shown.entries()) band(group.y, shown[i + 1]?.y ?? height, group.ink);
  }
  const mark = (name, x, y, color) => (CHART_MARKS[name] || CHART_MARKS.box).forEach((row, r) => {
    for (let c = 0; c < row.length; c++) if (row[c] === '#') { box(x + c + 1, y + r + 1, 1, 1, INK, 3); box(x + c, y + r, 1, 1, color, 1); }
  });
  // The head: the pace, and the last frames beside it, a column each, the line across at 60 a second.
  const pace = fit.idle ? 'idle' : fps ? String(fps) : '--', paceW = measure(pace);
  text(pace, PAD, 1, fit.idle ? DIM : frameChart.ink);
  const tag = backend === 'webgpu' ? 'wgpu' : backend === 'webgl2' ? 'wgl2' : '2d';
  const stack = PAD + paceW + 3 + measure(tag) + PAD <= width ? tag : '';
  const stackW = stack ? measure(stack) + 3 : 0;
  if (stack) text(stack, PAD + paceW + 3, 1, backend === 'webgpu' ? 0x5ee08a : backend === 'webgl2' ? 0xffc04d : 0xff5a4d);
  const gone = fit.omitted, more = gone && width >= 44 ? '+' + gone : '', moreW = more ? measure(more) + 2 : 0; // (groups left out for want of room, counted)
  if (more) text(more, width - PAD - moreW + 2, 1, DIM);
  const gx = PAD + paceW + 3 + stackW, gw = width - PAD - moreW - gx, gh = 7;
  if (spark && gw >= 6) {
    const high = ms => Math.min(gh, Math.max(1, Math.round(ms / 33.4 * 4)));
    box(gx, 1, gw, gh, WELL, 4);
    box(gx, 1 + gh - high(1000 / 60), gw, 1, 0x3b4d63, 3);
    frameChart.spark(gw, (i, ms, ink) => box(gx + i, 1 + gh - high(ms), 1, high(ms), ink, 2));
  }
  let y = HEAD;
  const valueW = Math.max(12, ...shown.flatMap(g => g.rows.map(r => r.text ? measure(r.text) : 0)));
  for (const g of shown) {
    if (g.folded) {
      // One row for the group: a pip a reading, and the worst one's number.
      const rank = r => r.ink === BAD ? 2 : r.ink === WARN ? 1 : 0, worst = g.rows.reduce((w, r) => rank(r) > rank(w) ? r : w, g.rows[0]);
      mark(worst.icon || 'box', PAD, y + 2, g.ink);
      const label = worst.text || '', labelW = label ? measure(label) : 0, pipsEnd = width - PAD - (labelW ? labelW + 2 : 0);
      let px = PAD + 7;
      for (const r of g.rows) { if (px + 3 > pipsEnd) break; box(px + 1, y + 4, 3, 3, INK, 3); box(px, y + 3, 3, 3, r.ink ?? g.ink, 1); px += 4; }
      if (label) text(label, width - PAD - labelW, y, worst.ink ?? VALUE);
      y += ROW;
      continue;
    }
    for (const r of g.rows) {
      if (r.icon) mark(r.icon, PAD, y + 2, r.words ? r.ink : g.ink);
      if (r.words != null) {
        const x = r.icon ? PAD + 7 : PAD;
        // Text drawn as geometry has no bitmap edge to clip to.
        let line = r.words.slice(0, width);
        while (line && measure(line) > width - PAD - x) line = line.slice(0, -1);
        if (line) text(line, x, y, r.icon ? 0xffd9c2 : VALUE);
        y += ROW;
        continue;
      }
      let x = PAD + 7;
      if (names) { text(r.label, x, y, g.ink); x += 18; }
      const tw = measure(r.text), bx = x, bw = width - PAD - valueW - 2 - bx;
      text(r.text, width - PAD - tw, y, r.ink && r.ink !== GOOD ? r.ink : VALUE);
      if (bars && bw >= 5 && (r.value != null || r.swing != null || r.parts)) {
        box(bx, y + 3, bw, 3, WELL, 3);
        if (r.parts) {
          // (Parts of a whole, each at least a column when it is there.)
          const sum = r.parts.reduce((n, [v]) => n + v, 0) || 1;
          let px = bx;
          for (const [v, color] of r.parts) { const w = v ? Math.max(1, Math.min(bx + bw - px, Math.round(v / sum * bw))) : 0; box(px, y + 3, w, 3, color, 2); px += w; }
        } else if (r.centered) {
          box(bx + Math.floor(bw / 2), y + 2, 1, 5, DIM, 2);
          box(bx + Math.round(Math.max(0, Math.min(1, r.value)) * (bw - 1)), y + 2, 1, 5, r.ink ?? g.ink, 1);
        } else if (r.swing != null) {
          // (A reading either side of nothing: from the middle out, a tick at the middle.)
          const mid = bx + Math.floor(bw / 2), w = Math.round(Math.abs(r.swing) * Math.floor(bw / 2));
          box(r.swing < 0 ? mid - w : mid + 1, y + 3, w, 3, r.swing < 0 ? 0xffa4ae : g.ink, 2);
          box(mid, y + 2, 1, 5, DIM, 1);
        } else if (r.value > 0) box(bx, y + 3, Math.max(1, Math.round(Math.min(1, r.value) * bw)), 3, r.ink ?? g.ink, 2);
      }
      y += ROW;
    }
  }
}

const marks = { wk: 'fast', pnt: 'box', cpu: 'fast', gpu: 'tri', mem: 'grid', pitch: 'wave' };
function layout(rows = [], { screenW = Infinity, screenH = Infinity, top = 6, margin = 6, backend = '2d' } = {}) {
  const width = panelWidth(screenW - 2 * margin);
  const room = screenH - top - margin;
  const kept = width < 34 ? [] : rows.slice(0, Math.max(0, Math.floor((room - HEAD) / ROW)));
  const readings = kept.map(row => typeof row === 'string' ? { words: row } : {
    icon: marks[row.label] || 'box', ...row,
    ink: row.ink ?? (row.value < .6 ? GOOD : row.value < .85 ? WARN : BAD),
  });
  const groups = readings.length ? [{ ink: chartInk.get('page'), rows: readings }] : [];
  const fit = fitFramePanel(groups, width, room, backend);
  return { ...fit, rows: kept, graph: width >= 30, left: Math.max(0, screenW - width - margin),
    top: Math.max(0, Math.min(top, screenH - fit.height)) };
}

export function createFrameChart() {
  const gaps = new Float32Array(MAX_COLUMNS);
  let head = 0, count = 0, previous = null, elapsed = 0;
  function reset() {
    head = count = elapsed = 0;
    previous = null;
  }
  function sample(now) {
    if (previous !== null && now > previous) {
      const gap = now - previous;
      if (count === MAX_COLUMNS) elapsed -= gaps[head];
      gaps[head] = gap;
      elapsed += gaps[head];
      head = (head + 1) % MAX_COLUMNS;
      count = Math.min(MAX_COLUMNS, count + 1);
    }
    previous = now;
  }

  return { sample, reset, layout, width: WIDE,
    draw(painter, fit) { drawPanel(this, painter, fit); },
    get fps() { return elapsed > 0 ? Math.round(count * 1000 / elapsed) : 0; },
    get ink() { return count ? frameInk(elapsed / count) : DIM; },
    spark(columns, drawColumn) {
      const n = Math.min(count, columns);
      for (let i = 0; i < n; i++) {
        const gap = gaps[(head + MAX_COLUMNS - n + i) % MAX_COLUMNS];
        drawColumn(columns - n + i, gap, frameInk(gap));
      }
    },
  };
}
