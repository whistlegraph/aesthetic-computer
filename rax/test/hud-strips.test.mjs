// 🧭 The top and the foot of the screen (hud-strips.mjs), which rax's view and uni's cockpit both stand their HUD by.
import test from 'node:test';
import assert from 'node:assert/strict';
import { ROW, ASK_ICON_W, placeSpans, topLeft, footRows, askRows } from '../hud-strips.mjs';
import { SYMBOLS } from '../symbols.mjs';

test('the status TV fills a square with a seven-row case between the antenna and feet',()=>{
  assert.equal(SYMBOLS.tv.length,9);
  assert.ok(SYMBOLS.tv.every(row=>row.length===9));
  assert.ok(SYMBOLS.tv.slice(1,-1).every(row=>row.replaceAll('.','').length>=7));
});

test('a place is x,y,z in its axes\' colours with dim commas, to a tenth, or whole on a tall screen', () => {
  const inks = { x: 'red', y: 'green', z: 'blue' };
  assert.deepEqual(placeSpans({ x: 1.26, y: -3, z: 10.04 }, inks, 'dim'), [
    { text: '1.3', color: 'red', gap: 0 }, { text: ',', color: 'dim', gap: 0 },
    { text: '-3.0', color: 'green', gap: 0 }, { text: ',', color: 'dim', gap: 0 },
    { text: '10.0', color: 'blue', gap: 0 }]);
  assert.deepEqual(placeSpans({ x: 1.26, y: -3, z: 10.6 }, inks, 'dim', true).map((s) => s.text), ['1', ',', '-3', ',', '11']);
});

test('the hint follows the place on its row when there is room, and goes under it when there is not', () => {
  const beside = topLeft({ width: 320, height: 240, safeX: 4, safeY: 4, label: { wide: 90, small: 60 }, hint: 80 });
  assert.equal(beside.sameLine, true);
  assert.equal(beside.rows, 1);
  assert.deepEqual(beside.label, { x: 4, y: 4 });
  assert.deepEqual(beside.hint, { x: 4 + 90 + 4, y: 4 });
  assert.deepEqual(beside.rect, { x: 4, y: 4, w: 90 + 4 + 80, h: ROW });
  // (a tall, narrow screen keeps the full type and wraps the hint three clear pixels under it)
  const under = topLeft({ width: 150, height: 300, safeX: 4, safeY: 4, label: { wide: 90, small: 60 }, hint: 80 });
  assert.equal(under.sameLine, false);
  assert.equal(under.compact, false);
  assert.deepEqual(under.hint, { x: 4, y: 4 + ROW + 3 });
  assert.deepEqual(under.rect, { x: 4, y: 4, w: 90, h: 2 * ROW + 3 });
  assert.equal(under.rows, 2.3);
});

test('a wide screen with no room takes the small type; a clock in the way sends the place under it', () => {
  const small = topLeft({ width: 100, height: 80, safeX: 4, safeY: 4, label: { wide: 120, small: 70 } });
  assert.equal(small.compact, true);
  assert.equal(small.labelW, 70);
  assert.equal(small.hint, null);
  const clock = { x: 60, h: 16 };
  const under = topLeft({ width: 200, height: 100, safeX: 4, safeY: 4, label: { wide: 120, small: 70 }, hint: 40, clock });
  assert.deepEqual(under.label, { x: 4, y: 4 + 16 + 2 });
  assert.equal(under.sameLine, true, 'under the clock the whole width is free');
  assert.equal(under.rows, (ROW + 18) / ROW);
});

test('a finger gets a corner at least `press` across and down, measured from the screen\'s corner', () => {
  const at = topLeft({ unit: 2, width: 640, height: 480, safeX: 8, safeY: 8, label: { wide: 60, small: 40 }, hint: 0, press: 88 });
  assert.deepEqual(at.rect, { x: 8, y: 8, w: 80, h: 80 });
});

test('the foot\'s rows stand in the bottom right, the last lowest, closer together on a short screen', () => {
  const tall = footRows({ width: 320, height: 240, safeX: 4, safeY: 4, wide: 100, count: 3 });
  assert.equal(tall.step, 14);
  assert.deepEqual(tall.box, { x: 320 - 4 - 102, y: 240 - 4 - 42 - 6, w: 102, h: 42 });
  assert.deepEqual([0, 1, 2].map(tall.up), [28, 14, 0]);
  const short = footRows({ unit: 2, width: 640, height: 400, safeX: 8, safeY: 8, wide: 100, count: 1 });
  assert.equal(short.step, 22);
  assert.deepEqual(short.box, { x: 640 - 8 - 104, y: 400 - 8 - 22 - 12, w: 104, h: 22 });
});

// What view.mjs worked out in place before the strips were shared: the corner must stand where it stood.
function cornerBefore({ unit, W, H, safeX, safeY, normalW, smallW, hintW, clockBox, seats, touch, pixel }) {
  const available = (clockBox?.x ?? W - safeX) - safeX - 2 * unit;
  const compact = !!seats || (H <= W && normalW > available);
  const labelW = compact ? smallW : normalW;
  const belowClock = labelW > available && clockBox ? clockBox.h + 2 * unit : 0;
  const hintOffset = labelW ? labelW + 4 * unit : 0;
  const sameLine = hintOffset + hintW <= (belowClock ? W - 2 * safeX : available);
  const wrapGap = hintW && !sameLine ? 3 * unit : 0;
  const h = (hintW && !sameLine ? 2 : 1) * 10 * unit + wrapGap;
  const buttonW = sameLine && hintW ? hintOffset + hintW : Math.max(labelW, hintW);
  const left = -W / 2 + safeX, y = H / 2 - safeY - 2 * unit, top = y - belowClock;
  return { compact, labelW, rows: (h + belowClock) / (10 * unit),
    rect: { x: safeX, y: safeY + belowClock, w: touch ? Math.max(buttonW, 44 * pixel - safeX) : buttonW, h: touch ? Math.max(h, 44 * pixel - safeY) : h },
    labelAt: [left + labelW / 2, top],
    hintAt: hintW ? [left + (sameLine ? hintOffset : 0) + hintW / 2, sameLine ? top : top - 10 * unit - wrapGap] : null };
}

test('rax\'s corner stands exactly where view.mjs put it before, on any screen', () => {
  let seed = 7;
  const rand = (n) => (seed = (Math.imul(1664525, seed) + 1013904223) >>> 0) % n;
  for (let i = 0; i < 4000; i++) {
    const unit = 1 + rand(3), W = (120 + rand(900)) * unit, H = (100 + rand(700)) * unit, safeX = (4 + rand(20)) * unit, safeY = (4 + rand(20)) * unit;
    const normalW = rand(4) ? (20 + rand(200)) * unit : 0, smallW = Math.round(normalW * 0.7), hintW = rand(3) ? (30 + rand(120)) * unit : 0;
    const clockBox = rand(2) ? { x: W - safeX - (20 + rand(80)) * unit, h: (8 + rand(20)) * unit } : null;
    const seats = !rand(4), touch = !rand(3), pixel = unit;
    const was = cornerBefore({ unit, W, H, safeX, safeY, normalW, smallW, hintW, clockBox, seats, touch, pixel });
    const now = topLeft({ unit, width: W, height: H, safeX, safeY, label: { wide: normalW, small: smallW }, hint: hintW, clock: clockBox, compact: seats, press: touch ? 44 * pixel : 0 });
    const across = (at, w) => at.x - W / 2 + w / 2, down = (at) => H / 2 - at.y - 2 * unit; // (as view.mjs turns them to its own space)
    assert.deepEqual({ compact: now.compact, labelW: now.labelW, rows: now.rows, rect: now.rect,
      labelAt: [across(now.label, now.labelW), down(now.label)], hintAt: now.hint ? [across(now.hint, hintW), down(now.hint)] : null }, was, `case ${i}`);
  }
});

test('rax\'s foot rows stand exactly where view.mjs put them before', () => {
  for (const [unit, W, H, safeX, safeY, wide, n] of [[1, 320, 200, 4, 4, 88, 3], [2, 1280, 720, 8, 12, 301, 1], [3, 900, 2000, 30, 44, 250, 5]]) {
    const rowStep = (H < 240 * unit ? 11 : 14) * unit, h = rowStep * n, lift = 6 * unit, w = wide + 2 * unit;
    const foot = footRows({ unit, width: W, height: H, safeX, safeY, wide, count: n });
    assert.deepEqual(foot.box, { x: W - safeX - w, y: H - safeY - h - lift, w, h });
    for (let i = 0; i < n; i++) assert.equal(foot.up(i), (n - 1 - i) * rowStep);
  }
});

// 🎨 The actions' colours, the legend's rows and the top right's clock and fit moved here from rax's view (2026-12-13);
// the old code is kept below as it was, and the moved code must say the same.
import { clockSpans, connectionStrip, fitTopRight, colourRow, legendSpanRows, cornerCard, ACTION_COLORS } from '../hud-strips.mjs';
import { hintSpans, THEME } from '../highlight.mjs';
const OLD = (() => {
const OLD_COLORS = {
  move: 0x6bb6ff, turn: 0x8fd3ff, look: 0x8fd3ff, jump: 0x3fb950, jumps: 0x3fb950,
  camera: 0xb46bff, build: 0xffe066, builds: 0xffe066, use: 0xff9f43, drop: 0xff6b6b,
  cursor: 0x00ffff, paint: 0xff7ac8, chalk: 0xe8e8e8, rooms: 0x2ec4b6, 'lock on': 0x00ffff, lock: 0x00ffff, watch: 0x00ffff, hunt: 0x00ffff, release: 0x00ffff, remove: 0xff6b6b, cancel: 0xff6b6b, prompt: 0xb0b0ff, '$ list': 0xffd28a, list: 0xffd28a, chat: 0x9be7a0,
  change: 0xffe066, next: 0x00ffff, unlock: 0x00ffff,
  train: 0xd7a6ff, up: 0x3fb950, down: 0xff9f43, roll: 0xff7ac8, zoom: 0x8fd3ff, density: 0xb0b0ff, fast: 0xffe066, boost: 0xffe066, drone: 0xb46bff, warp: 0x5ef2c8, bike: 0x5ef2c8, 'full screen': 0xb0b0ff,
};
const actionColor = (text) => {
  const word = text.replace(/^[\s:]*(drag to )?/, '').trim();
  return OLD_COLORS[word] ?? null;
};
// Split a text run on its separators: the verbs take their colours, the
// slashes and colons stay dim.
const colourWords = (s) =>
  s.text.split(/(\s*\/\s*)/).filter(Boolean).map((t) => {
    const c = /^\s*\/\s*$/.test(t) ? null : actionColor(t);
    return { ...s, text: t, color: c ?? s.color };
  });
function colourRow(spans) {
  const out = spans.flatMap((s) => (s.text && !s.badge ? colourWords(s) : [s]));
  for (let i = out.length - 1, next = null; i >= 0; i--) {
    const s = out[i];
    if (s.cap) { if (next) out[i] = { ...s, color: next }; }
    else if (s.text && OLD_COLORS[s.text.replace(/^[\s:]*(drag to )?/, '').trim()]) next = s.color;
    else if (s.text && /\//.test(s.text)) next = null;
  }
  return out;
}
  function legendRows(input, held, lines, own) {
    const down = new Set(held[input === 'keys' ? 'keys' : input] || []);
    const lit = (code) => (Array.isArray(code) ? code.some((c) => down.has(c)) : down.has(code));
    return lines.map((line) => {
      const spans = typeof line === 'string'
        ? hintSpans(line, THEME.dim, !!own).map((s) => (s.badge && down.has(s.badge) ? { ...s, lit: true } : s))
        : line.map((part) => typeof part === 'string' ? { text: part, color: THEME.dim } : { cap: part[0], lit: lit(part[1]) });
      return Object.assign(colourRow(spans), { legend: true });
    });
  }
  function clock(clockDate) {
    const clockText = clockDate.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit', second: '2-digit' }).toLowerCase().replace(/\s+/g, ' ');
    const byDay = clockDate.getHours() >= 6 && clockDate.getHours() < 18;
    const digits = clockText.match(/^(\d+):(\d+):(\d+)\s*(.*)$/);
    let clockTime = [{ t: clockText, c: 0xd0d4e0, gap: 0 }];
    if (digits) {
      const [, hour, minute, seconds, half] = digits;
      clockTime = [
        { t: hour, c: 0xffffff, gap: 1 }, { t: ':', c: 0x8b90a0, gap: 1 },
        { t: minute, c: 0xd0d4e0, gap: 1 }, { t: ':', c: 0x8b90a0, gap: 1 },
        { t: seconds, c: 0x8b90a0, gap: half ? 3 : 0 },
      ];
      if (half) clockTime.push({ t: half, c: byDay ? 0xffb86b : 0xb46bff, gap: 0 });
    }
    return clockTime;
  }
  function fit(line, clockTime, text, available, widthOf, unit) {
    const wide = widthOf(line);
    if (text && wide * unit > available) {
      const compact = [line[0], ...clockTime];
      if (widthOf(compact) * unit > available) return { line: [line[0]], wide: line[0].w };
      return { line: compact, wide: widthOf(compact) };
    }
    return { line, wide };
  }
  return { colours: OLD_COLORS, colourRow, legendRows, clock, fit };
})();

const LINES = [
  '{w}{a}{s}{d} move / mouse look', '{tab} wrist: every key', '[LS] move / [RS] look', 'hold [Y] take body', '{q} take body',
  '[LT] zoom / [RT] boost', '[RB] watch / [B] warp / [Y] camera', 'hold [L][R]: [D+] look', '[DV] density', '{\\} outline on',
  '{space} jump / hold {shift} duck', 'drag to paint / [X] drop', '{esc} frees the mouse', 'tap [LB] wrist: every button',
];
const TABLE = [
  [['w', 'KeyW'], ['a', 'KeyA'], ['s', 'KeyS'], ['d', 'KeyD'], ' move'],
  [['e', 'KeyE'], ' fast / ', ['v', 'KeyV'], ' drone'],
  [['caps', 'CapsLock'], ' lock / ', ['f', 'KeyF'], ' full screen / ', ['b', 'KeyB'], ' warp'],
];

test('the actions\' colours are rax\'s, every one', () => assert.deepEqual(ACTION_COLORS, OLD.colours));

test('a row is coloured as rax coloured it', () => {
  for (const line of LINES) for (const color of [THEME.text, THEME.dim, 0xffffff])
    assert.deepEqual(colourRow(hintSpans(line, color)), OLD.colourRow(hintSpans(line, color)), line);
});

test('a legend\'s rows are rax\'s, lit and unlit, on keys and on a pad', () => {
  const helds = [{}, { keys: ['KeyW', 'KeyE'] }, { pad: ['LS', 'B'] }, { keys: ['CapsLock'], pad: ['Y'] }];
  for (const held of helds) {
    assert.deepEqual(legendSpanRows('keys', held, TABLE, hintSpans, THEME.dim), OLD.legendRows('keys', held, TABLE, false));
    assert.deepEqual(legendSpanRows('pad', held, LINES, hintSpans, THEME.dim), OLD.legendRows('pad', held, LINES, false));
    assert.deepEqual(legendSpanRows('pad', held, LINES, hintSpans, THEME.dim, true), OLD.legendRows('pad', held, LINES, true));
  }
  assert.equal(legendSpanRows('keys', {}, TABLE, hintSpans, THEME.dim)[0].legend, true);
});

test('a world\'s own words take its colours, and lend them to the key before them', () => {
  const row = colourRow(hintSpans('{c} chart / {b} home', THEME.dim), { chart: 0x123456 });
  assert.equal(row.find((s) => s.text === ' chart').color, 0x123456);
  assert.equal(row.find((s) => s.cap === 'c').color, 0x123456);
  assert.equal(row.find((s) => s.cap === 'b').color, undefined);
});

test('the clock is rax\'s, every second of a day', () => {
  for (let s = 0; s < 86400; s += 7) {
    const date = new Date(2026, 11, 13, 0, 0, s);
    assert.deepEqual(clockSpans(date), OLD.clock(date));
  }
});

test('a strip without optional readouts keeps the original clock fallback', () => {
  const widthOf = (parts) => parts.reduce((w, p, n) => w + (p.t ? p.t.length * 4 : p.w) + (n < parts.length - 1 ? p.gap : 0), 0);
  const clock = clockSpans(new Date(2026, 11, 13, 21, 5, 9));
  const badge = { badge: 'd29cd3c', w: 32, gap: 6 }, rest = [{ miniChart: true, w: 16, gap: 2 }, { t: '60fps', c: 1, gap: 5 }];
  for (const line of [[badge, ...rest, ...clock], [...rest, ...clock]])
    for (const unit of [1, 2, 3]) for (let available = 0; available < 400; available += 3)
      assert.deepEqual(fitTopRight(line, clock, available, widthOf, unit), OLD.fit(line, clock, !!line[0].badge, available, widthOf, unit));
});

test('Rax keeps the prompt fixed, then drops numbers and shortens both graphs to fit', () => {
  const widthOf = parts => parts.reduce((w, p, i) => w + (p.t ? p.t.length * 4 : p.w) + (i ? parts[i-1].gap : 0), 0);
  const clock = [{ t: '12:12:12', gap: 0 }];
  const badge = { badge: 'd29cd3c', w: 32, gap: 6 };
  const rest = [
    { miniChart: true, w: 16, gap: 2 }, { t: '60fps', gap: 5, readout: true },
    { link: {}, w: 12, gap: 2 }, { t: '145ms', gap: 6, readout: true },
    { t: 'CA', gap: 6 }, ...clock,
  ];
  for (const line of [[badge, ...rest], rest]) {
    for (const unit of [1, 2, 3]) {
      const fit = w => fitTopRight(line, clock, w * unit, widthOf, unit);
      assert.deepEqual(fit(widthOf(line)), { line, wide: widthOf(line) });
      const icons = fit(widthOf(line) - 1);
      assert(!icons.line.some(p => p.readout));
      const graphs = parts => parts.filter(p => p.miniChart || p.link).map(p => p.w);
      assert.deepEqual(graphs(icons.line), [16, 12]);
      assert.deepEqual(graphs(fit(icons.wide - 1).line), [8, 6]);
      assert.deepEqual(fit(0), { line: [], wide: 0 });
      for (let w = 0; w < 220; w++) {
        const shown = fit(w);
        assert(shown.wide <= w);
        assert.equal(shown.wide, widthOf(shown.line));
      }
    }
  }
  const prompt = topLeft({ width: 307, height: 219, safeX: 14, safeY: 6, safeRight: 6,
    label: { wide: 72, small: 38 }, hint: 54 });
  assert.deepEqual(prompt.label, { x: 14, y: 6 });
  assert.equal(prompt.hint.y, 6);
  const room = 307 - 6 - prompt.rect.x - prompt.rect.w - 2;
  assert(fitTopRight([badge, ...rest], clock, room, widthOf).wide <= room);
});

test('the bottom left stands the portrait over the name, both on the corner\'s margins', () => {
  const card = cornerCard({ height: 240, safeX: 6, safeY: 6 });
  assert.deepEqual(card.name, { x: 6, y: 224 });
  assert.deepEqual(card.portrait, { x: 7, y: 196, w: 24, h: 24 });
  assert.deepEqual(card.frame, { x: 6, y: 195, w: 26, h: 26 });
  assert.ok(card.portrait.y + card.portrait.h < card.name.y);
});

test('compact asks use one line, without machine, model, worker or helper details at any width', () => {
  const board = { agent: 'codex', machine: 'testbox', waiting: 1, asks: [
    { id: 'a12345', status: 'working', summary: 'move the guide to the top left', agent: 'worker', helpers: 2, names: ['helper'], tokens: 35432 },
    { id: 'bbbbbb', status: 'queued', summary: 'change the lights' },
  ] };
  const measure = s => s.length * 5;
  for (let width = 0; width <= 480; width++) {
    const rows = askRows(board, width, measure);
    const text = rows.flatMap(r => r.parts.map(p => p.t)).join(' ');
    assert.doesNotMatch(text, /aesel|testbox|codex|worker|helper|sub|\$/);
    for (const row of rows) {
      assert(row.wide <= width);
      assert.equal(row.wide, row.parts.reduce((w, p) => w + 5 + measure(p.t) + (p.donkey ? ASK_ICON_W : 0), -5));
    }
    assert(!text.includes('working'));
    if (width >= 110) assert.match(text, /^🗣 1 queued 1 active/);
    if (width === 155) {
      assert.equal(rows.length, 1);
      assert.match(text, /move.*\.\.\.$/);
    }
    if (width === 400) {
      assert.equal(rows.length, 2);
      assert.match(text, /move the guide to the top left 35,432 tok bbbbbb queued change the lights/);
    }
  }
  assert.deepEqual(askRows(null), []);
  assert.deepEqual(askRows({ ...board, asks: [] }, 400, measure), []);
});

test('each visible request keeps its ID, status and title together on one line', () => {
  const board = { waiting: 1, asks: [
    { id: '100001', status: 'testing', summary: 'show summaries in the queue', checks: 4 },
    { id: '100002', status: 'queued', summary: 'move the guide' },
    { id: '100003', status: 'done', summary: 'fix layout', tokens: 100, usd: 0.23 },
    { id: '100004', status: 'failed', reason: 'tests' },
  ] };
  const rows = askRows(board, 400, s => s.length * 5);
  assert.deepEqual(rows.map(r => r.parts.map(p => p.t).join(' ')), [
    '🗣 1 queued 1 active 100001 testing 4 passed show summaries in the queue',
    '100002 queued move the guide', '100003 done fix layout 100 tok $0.23', '100004 failed tests',
  ]);
});

test('queue depth and active work stay separate, even when the board is full', async () => {
  const { smallWidth } = await import('../paint.mjs');
  for (const [waiting, states, active] of [
    [1, ['queued', 'done', 'failed', 'stopped'], '0'],
    [0, ['working', 'working'], '2'],
    [10, ['working', 'working', 'queued', 'queued', 'queued'], '2'],
    [0, ['approval', 'retrying', 'paused'], '1'],
    [0, ['testing', 'deploying'], '2'],
    [0, Array(5).fill('working'), '5+'],
  ]) {
    const asks = states.map((status, i) => ({ id: 'abcde' + i, status }));
    for (const width of [55, 96, 400]) {
      const [row] = askRows({ waiting, asks }, width, smallWidth);
      const suffix = width === 55 ? ['', ''] : [' queued', ' active'];
      assert.equal(row.parts[0].t, '🗣 ' + waiting + suffix[0]);
      assert.equal(row.parts[1].t, active + suffix[1]);
      assert.equal(row.parts[1].donkey, active === '0' ? 'idle' : 'busy');
      assert(row.wide <= width);
    }
  }
  const [done] = askRows({ waiting: 0, asks: [{ id: 'abc123', status: 'done' }] }, 96, smallWidth);
  assert.deepEqual(done.parts.map(p => p.t), ['abc123', 'done']);
});

test('a stalled link puts an X in the graph and drops its readout', () => {
  const link = {label:'STALLED', bars:0, stalled:true};
  const parts = connectionStrip(link);
  assert.equal(parts.length,1);
  assert.ok(parts[0].crossed && parts[0].link === link);
  assert.equal(connectionStrip({...link,label:'OFFLINE'})[1].t,'offline');
  assert.equal(connectionStrip({label:'42 MS',bars:4})[1].t,'42 ms');
});

test("a compact fleet strip keeps both proxes and fits every width",async()=>{
  const {smallWidth} = await import("../paint.mjs");
  const board = {active:2,waiting:0,asks:[
    {id:"da409b",prox:"mavoki",project:"ac",status:"reviewing"},
    {id:"bbbbbb",prox:"zosapu",project:"rax",status:"testing"},
  ]};
  for (let w=1;w<=320;w++) {
    const rows = askRows(board,w,smallWidth);
    for (const row of rows) assert.ok(row.wide<=w);
    if (w<65) continue;
    const labels = rows.map(row=>row.parts.map(p=>p.t).join(" "));
    assert.equal(labels.length,2);
    assert.match(labels[0],/mavoki.*review/);
    assert.match(labels[1],/zosapu.*test/);
    if (w>=100) assert.match(labels[0],/da409b/);
  }
});

test("compact parallel slots use the same columns when prox lengths differ",async()=>{
  const {smallWidth} = await import("../paint.mjs");
  const board = {active:2,waiting:0,asks:[
    {id:"35431b",prox:"robomo",project:"ac",status:"reviewing"},
    {id:"e6669d",prox:"rif",project:"rax",status:"reviewing"},
  ]};
  for (let width=67;width<200;width++) {
    const rows = askRows(board,width,smallWidth);
    const labels = rows.map(row=>row.parts.map(p=>p.t));
    assert.equal(labels[0][0],"AC robomo");
    assert.equal(labels[1][0],"RAX rif");
    assert.equal(labels[0].length,labels[1].length);
    assert.equal(labels[0].at(-1),labels[1].at(-1));
  }
});
