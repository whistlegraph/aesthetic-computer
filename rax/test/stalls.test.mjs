import test from 'node:test';
import assert from 'node:assert/strict';
import { Stalls, cause, framePaceRow, stallRow } from '../stalls.mjs';

test('regular callbacks that drop drawing produce one report upon recovery', () => {
  let now = 0;
  const sent = [];
  const stalls = new Stalls({ now: () => now, send: row => sent.push(row) });
  function frame(at, drawn, watched = true) {
    now = at;
    stalls.begin(at, watched, { backend: 'webgpu' });
    if (drawn) stalls.submitted();
  }
  frame(0, true);
  for (let i = 1; i <= 20; i++) frame(i * 16, false);
  frame(336, true);
  frame(352, true);
  assert.equal(sent.length, 1);
  assert.deepEqual([sent[0].cause, sent[0].gap, sent[0].missed], ['draw', 336, 20]);
  assert.equal(stallRow(sent[0]).backend, 'webgpu');
  frame(368, false);
  frame(384, true);
  assert.equal(stallRow(stalls.list.at(-1)).gap, 32);
  assert.equal(stallRow({ cause: 'draw', gap: 32 }), null);
  frame(400, false, false);
  frame(5000, true);
  assert.equal(stalls.count, 2);
});

test('a stall is blamed on the largest thing seen inside it', () => {
  assert.equal(cause({ gap: 100, work: 80, render: 70 }), 'render');
  assert.equal(cause({ gap: 100, work: 80, render: 10 }), 'step');
  assert.equal(cause({ gap: 100, work: 5, message: 60, messageType: 'objects' }), 'socket:objects');
  assert.equal(cause({ gap: 100, work: 5, message: 60, messageType: '<b>' }), 'socket:other');
  assert.equal(cause({ gap: 100, work: 5, message: 3 }), 'starved');
});

test('only watched gaps count, and reports are rate limited', () => {
  const sent = [];
  let clock = 0;
  const s = new Stalls({ send: (m) => sent.push(m), now: () => clock });
  s.begin(0, true);
  s.end({ work: 4, render: 2 });
  s.begin(16, true);
  assert.equal(s.count, 0);
  s.handled('objects', 70);
  clock = 116;
  s.begin(116, true, { building: 1 });
  assert.equal(s.count, 1);
  assert.equal(sent[0].cause, 'socket:objects');
  assert.equal(sent[0].building, 1);
  // Coming back from a hidden tab is not a stall.
  s.begin(132, false);
  s.begin(5000, true);
  assert.equal(s.count, 1);
  // A second one inside the same quarter second is counted and waits its turn.
  s.end({ work: 90, render: 80 });
  clock = 5100;
  s.begin(5100, true);
  s.end({ work: 90, render: 80 });
  clock = 5200;
  s.begin(5200, true);
  assert.equal(s.count, 3);
  assert.equal(sent.length, 2);
  assert.match(s.note(), /^3 stalls 100ms render$/);
});

test('the server keeps numbers and known words only', () => {
  const row = stallRow({ gap: 120.4, work: 3, cause: 'socket:objects', messageType: 'objects', backend: 'webgpu',
    agent: 'safari', hosted: true, handle: '@someone', building: 2, objects: 1e12 }, { at: 1, session: 'ab', revision: 'r' });
  assert.deepEqual(row, { at: 1, session: 'ab', revision: 'r', cause: 'socket:objects', gap: 120, work: 3,
    building: 2, objects: 600000, messageType: 'objects', backend: 'webgpu', agent: 'safari', hosted: true });
  assert.equal(stallRow({ gap: 120, cause: 'because <script>' }), null);
  assert.equal(stallRow({ gap: 10, cause: 'starved' }), null);
});

test('a stall during a dead socket is held and sent when it opens', () => {
  const sent = [];
  let clock = 1000, open = false;
  const s = new Stalls({ send: (m) => (open ? (sent.push(m), true) : false), now: () => clock });
  s.begin(1000, true);
  s.end({ work: 90, render: 80 });
  clock = 1100;
  s.begin(1100, true);
  assert.equal(s.count, 1);
  assert.equal(sent.length, 0);
  open = true;
  clock = 3100;
  s.begin(3100, false);
  assert.equal(sent.length, 1);
  assert.equal(sent[0].ago, 2000);
  assert.equal(stallRow(sent[0], { at: 5000 }).at, 3000);
});

test('a quiet server is a net stall, but only while watched', () => {
  const sent = [];
  let clock = 1000;
  const s = new Stalls({ send: (m) => (sent.push(m), true), now: () => clock });
  const frames = (until, watching = true) => {
    for (; clock < until; clock += 16) s.begin(clock, watching, { rtt: 40 });
  };
  frames(1032); s.heard();
  frames(1064); s.heard();
  frames(1664); s.heard(); // Frames kept coming; the server said nothing.
  assert.equal(s.count, 1);
  assert.match(s.note(), /^1 stalls \d+ms net$/);
  frames(2000);
  assert.equal(sent[0].cause, 'net');
  assert.equal(sent[0].rtt, 40);
  assert.equal(stallRow(sent[0]).cause, 'net');
  // Hidden, then back: the silence in between is not counted.
  frames(2100, false); clock = 9000; s.heard();
  s.begin(clock, true); clock += 16; s.heard();
  assert.equal(s.count, 1);
});

test('a slow run on the card is one gpu row, its worst frame', () => {
  const sent = [];
  let clock = 1000;
  const s = new Stalls({ send: (m) => (sent.push(m), true), now: () => clock });
  const frame = (ms, queued) => {
    s.begin(clock, true, { building: 1 });
    if (ms) s.gpu(ms, queued);
    clock += 16;
  };
  frame(9, 1); frame(12, 1);
  assert.equal(s.count, 0);
  frame(70, 3); frame(180, 9); frame(90, 4);
  assert.equal(s.count, 0); // Still behind: the row waits for the worst.
  frame(8, 1);
  assert.equal(s.count, 1);
  frame(0); frame(0);
  assert.deepEqual({ cause: sent[0].cause, gap: sent[0].gap, queued: sent[0].queued, building: sent[0].building },
    { cause: 'gpu', gap: 180, queued: 9, building: 1 });
  assert.equal(stallRow(sent[0]).queued, 9);
  // A card that never catches up still reports, once a second.
  for (let i = 0; i < 70; i++) frame(120, 6);
  assert.equal(s.count, 2);
  frame(8, 0); // And the rest of that run closes when it does.
  assert.equal(s.count, 3);
  // Nobody looking: nothing is opened.
  s.begin(clock, false); s.gpu(400, 20);
  s.begin(clock + 16, false); s.gpu(5, 0);
  assert.equal(s.count, 3);
});

test('steady 30 FPS reaches the pace history without consuming a stall report', () => {
  const sent = [];
  const s = new Stalls({ send: row => sent.push(row) });
  const context = { backend: 'webgpu', qualityLevel: 2 };
  for (let i = 0; i <= 150; i++) s.begin(i * 1000 / 30, true, context);
  assert.equal(s.count, 0);
  assert.deepEqual(sent, [{ type: 'frame-pace', fps: 30, watchedMs: 5000,
    below60Ms: 5000, qualityLevel: 2, backend: 'webgpu' }]);
  s.begin(5010, false);
  s.begin(60000, true, context);
  for (let i = 1; i <= 300; i++) s.begin(60000 + i * 1000 / 59.94, true, { ...context, qualityLevel: 0 });
  assert.equal(s.count, 0);
  assert.equal(sent.length, 2);
  assert.equal(sent[1].fps, 60);
  assert.equal(sent[1].qualityLevel, 0);
  assert.equal(sent[1].below60Ms, 5000);
  assert.equal(sent[1].watchedMs, 10005);
  assert.equal(s.frames().below60Ms, 5000);
});

test('pace rows validate totals and quality and retain only performance fields', () => {
  const data = { fps: 30, watchedMs: 5000, below60Ms: 4000, qualityLevel: 3, backend: 'webgpu' };
  assert.deepEqual(framePaceRow({ ...data, handle: 'private' }, { at: 1, session: 'test' }),
    { at: 1, session: 'test', ...data });
  for (const invalid of [{ below60Ms: 6000 }, { watchedMs: -1 }, { fps: Infinity }, { qualityLevel: 5 }])
    assert.equal(framePaceRow({ ...data, ...invalid }), null);
  assert.equal(stallRow({ cause: 'render', gap: 80, qualityLevel: 2 }).qualityLevel, 2);
});

test('software draws retain the renderer label without admitting arbitrary backend strings', () => {
  for (const backend of ['webgpu', 'webgl2', 'canvas2d', 'unknown']) {
    const expected = backend === 'unknown' ? undefined : backend;
    const pace = { fps: 26, watchedMs: 5000, below60Ms: 5000, qualityLevel: 0, backend };
    assert.equal(framePaceRow(pace).backend, expected);
    assert.equal(stallRow({cause: 'render', gap: 80, backend}).backend, expected);
  }
});

test('pace averages fresh watched draws, keeps GPU peak and clears each interval', () => {
  const sent = [], s = new Stalls({ send: m => sent.push(m) });
  const context = { backend: 'webgpu', qualityLevel: 4 };
  const sections = new Float32Array(8).fill(1);
  s.begin(0, false);
  s.end({ render: 999, sections, gpuMax: 999 });
  for (let i = 0; i <= 250; i++) {
    s.begin(i * 20, true, context);
    if (i < 2) {
      sections[0] = i ? 20 : 10;
      s.end({ render: i ? 34 : 24, sections, triangles: 100 + 2 * i, gpuMax: i ? 4 : 11,
        presentMs: i ? 8.125 : 3, gpuPending: i ? 1 : 3 });
    } else s.end({ work: 1 });
  }
  const row = framePaceRow(sent[0]);
  assert.equal(row.draws, 2);
  assert.equal(row.renderMs, 29);
  assert.equal(row.triangles, 101);
  assert.equal(row.gpuMaxMs, 11);
  assert.equal(row.presentMaxMs, 8.13);
  assert.equal(row.gpuPendingMax, 3);
  for (const v of [-1, Infinity, 60001, '42', null]) {
    const sanitized = framePaceRow({ ...sent[0], gpuPendingMax: v, presentMaxMs: v });
    assert.equal(sanitized.gpuPendingMax, undefined);
    assert.equal(sanitized.presentMaxMs, undefined);
  }
  assert.equal(framePaceRow({ ...sent[0], gpuPendingMax: 65 }).gpuPendingMax, undefined);
  assert.equal(row.sectionMs.world, 15);
  assert.equal(row.sectionMs['hud+card'], 1);
  assert.equal(stallRow({ cause: 'render', gap: 80, qualityLevel: 4 }).qualityLevel, 4);
  sent[0].sectionMs.handle = 'private';
  assert.deepEqual(framePaceRow(sent[0]).sectionMs, row.sectionMs);
  for (const v of [-1, Infinity, 60001, '42', null]) {
    sent[0].sectionMs.world = v;
    assert.equal(framePaceRow(sent[0]).sectionMs, undefined);
  }
  for (let i = 251; i <= 500; i++) s.begin(i * 20, true, context);
  assert.equal(sent[1].sectionMs, undefined);
  assert.equal(sent[1].gpuMaxMs, undefined);
  assert.equal(sent[1].gpuPendingMax, undefined);
  assert.equal(sent[1].presentMaxMs, undefined);
});

test('a refresh dropped once a second is named in the pace row: what it was, what came before it and how often', () => {
  let clock = 0;
  const sent = [], s = new Stalls({ send: m => sent.push(m), now: () => clock });
  const context = { backend: 'webgpu', qualityLevel: 0 }, sections = new Float32Array(8).fill(0.5);
  // Sixty a second, and every 1040 ms one frame comes a refresh late: the first few after a frame that drew long, the rest after nothing of ours.
  let at = 0, next = 1040, late = 0;
  const frame = (gap, cost) => {
    at += gap;
    clock = at + (gap > 25 ? 3 : 0); // (a late frame also waited three milliseconds to be run)
    s.begin(at, true, context);
    sections[0] = cost.render - 3.5;
    s.end({ ...cost, sections });
  };
  s.begin(0, true, context);
  s.end({ work: 5, render: 4, sections });
  while (sent.length < 2) {
    if (at >= next) { next += 1040; frame(33.4, { work: 5, render: 4 }); late++; }
    else frame(16.7, at + 16.7 >= next && late < 2 ? { work: 30, render: 28 } : { work: 5, render: 4 });
  }
  const [first, second] = sent.map((row) => framePaceRow({ ...row, handle: 'private' }));
  assert.equal(first.fps, 59);
  assert.deepEqual(first.slow, { frames: 4, render: 2, step: 0, socket: 0, starved: 2, workMs: 17.5, renderMs: 16, messageMs: 0, waitMs: 3, everyMs: 1035 });
  // (The long frame is in the peaks though the means hide it: the section that grew is named.)
  assert.equal(first.renderMs < 5, true);
  assert.equal(first.renderMaxMs, 28);
  assert.equal(first.workMaxMs, 30);
  assert.equal(first.sectionMaxMs.world, 24.5);
  assert.equal(first.sectionMaxMs['hud+card'], 0.5);
  // Each row is its own five seconds.
  assert.deepEqual(second.slow, { frames: 5, render: 0, step: 0, socket: 0, starved: 5, workMs: 5, renderMs: 4, messageMs: 0, waitMs: 3, everyMs: 1035 });
  assert.equal(second.renderMaxMs, 4);
  assert.equal(second.sectionMaxMs.world, 0.5);
  assert.equal(s.count, 0, 'a dropped refresh is not a stall');
});

test('a late frame behind a long message is the socket\'s, and the server keeps only counts and milliseconds', () => {
  const sent = [], s = new Stalls({ send: m => sent.push(m) });
  const context = { backend: 'webgl2', qualityLevel: 1 };
  for (let i = 0, at = 0; sent.length < 1; i++) {
    s.begin(at, true, context);
    s.end({ work: 2 });
    if (i === 30) s.handled('snapshot', 22);
    at += i === 30 ? 40 : 16.7;
  }
  assert.deepEqual(sent[0].slow, { frames: 1, render: 0, step: 0, socket: 1, starved: 0, workMs: 2, renderMs: 0, messageMs: 22, waitMs: 0 });
  const pace = { fps: 60, watchedMs: 5000, below60Ms: 0, qualityLevel: 0 }, slow = { frames: 2, render: 1, step: 0, socket: 0, starved: 1 };
  assert.deepEqual(framePaceRow({ ...pace, slow: { ...slow, everyMs: 1000, workMs: '9', handle: 'private' } }).slow, { ...slow, everyMs: 1000 });
  for (const bad of [{ frames: 0 }, { frames: 41 }, { frames: 2.5 }, { render: -1 }, { starved: 'many' }, { step: undefined }])
    assert.equal(framePaceRow({ ...pace, slow: { ...slow, ...bad } }).slow, undefined);
  assert.equal(framePaceRow({ ...pace, slow: 'often' }).slow, undefined);
});

test('a page that is slow all the time sends no list of late frames', () => {
  const sent = [], s = new Stalls({ send: m => sent.push(m) });
  for (let i = 0; i <= 300; i++) s.begin(i * 1000 / 30, true, { backend: 'webgpu', qualityLevel: 0 });
  assert.equal(sent.length, 2);
  assert.equal(sent[0].slow, undefined);
  assert.equal(sent[1].slow, undefined, 'and the count starts again each row');
});
