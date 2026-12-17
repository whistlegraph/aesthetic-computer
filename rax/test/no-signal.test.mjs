import test from 'node:test';
import assert from 'node:assert/strict';
import { signalStrength, signalOpacity, SIGNAL, signalStep, signalCut, retryIn, signalLine, noSignalFrame } from '../no-signal.mjs';

const run = (frames, from = { since: null, shown: false, cutAt: null }) => frames.reduce((s, f) => signalStep(s, { wanted: true, open: false, closed: false, pictured: false, online: true, ...f }), from);

test('a socket that opens inside its grace never shows the screen', () => {
  let s = run([{ now: 0 }, { now: 400 }, { now: SIGNAL.grace - 1 }]);
  assert.equal(s.shown, false);
  s = run([{ now: 900, open: true }, { now: 1000, open: true, pictured: true }], s);
  assert.deepEqual(s, { since: null, shown: false, cutAt: null }); // (and nothing to cut from)
});

test('a socket still opening past its grace is no signal', () => {
  const s = run([{ now: 100 }, { now: 100 + SIGNAL.grace }]);
  assert.equal(s.shown, true);
  assert.equal(s.since, 100);
});

test('a closed socket, or a browser offline, is no signal at once', () => {
  assert.equal(run([{ now: 5, closed: true }]).shown, true);
  assert.equal(run([{ now: 5, online: false }]).shown, true);
});

test('a picture held through an outage keeps the screen away', () => {
  assert.equal(run([{ now: 0, closed: true, pictured: true }, { now: 9000, closed: true, pictured: true }]).shown, false);
});

test('once up it stays up through the socket opening, and cuts at the first picture', () => {
  let s = run([{ now: 0, closed: true }, { now: 5000, closed: true }, { now: 5100, open: true }]);
  assert.equal(s.shown, true);
  assert.equal(s.since, 0);
  s = run([{ now: 5200, open: true, pictured: true }], s);
  assert.deepEqual(s, { since: null, shown: false, cutAt: 5200 });
  assert.equal(signalCut(s, 5200), 0);
  assert.ok(signalCut(s, 5200 + SIGNAL.cut / 2) > 0.49);
  assert.equal(signalCut(s, 5200 + SIGNAL.cut), null);
  assert.equal(run([{ now: 6000, open: true, pictured: true }], s).cutAt, 5200); // (one cut, not one a frame)
});

test('a page not looking for a room has no screen and no cut', () => {
  const up = run([{ now: 0, closed: true }]);
  assert.deepEqual(signalStep(up, { now: 10, wanted: false, open: false, closed: true, pictured: false }), { since: null, shown: false, cutAt: null });
});

test('the server is asked again as before for ten seconds, then less often, never past eight seconds apart', () => {
  const mid = () => 0.5;
  assert.deepEqual([0, 1, 2, 3, 4, 5, 6, 7, 20].map((n) => retryIn(n, mid)), [1000, 2000, 2000, 2000, 2000, 4000, 8000, 8000, 8000]);
  for (let n = 0; n < 30; n++) for (const r of [0, 0.999, NaN, -3, 7]) {
    const ms = retryIn(n, () => r);
    assert.ok(Number.isFinite(ms) && ms >= 750 && ms <= 8000, `${n} ${r} ${ms}`);
  }
  assert.equal(retryIn(6, () => 0), 6000);
  assert.equal(retryIn(6, () => 1), 8000);
  assert.equal(retryIn(-2, mid), 1000);
  assert.equal(retryIn(NaN, mid), 1000);
});

test('a planned restart retries promptly, with jitter, then returns to the usual backoff', () => {
  const mid = () => .5;
  assert.deepEqual([1,2,3,4,5,6].map(n => retryIn(n, mid, true)), [180,360,720,2000,4000,8000]);
  assert.equal(retryIn(1, () => 0, true), 135);
  assert.equal(retryIn(1, () => 1, true), 225);
  assert.equal(retryIn(1, mid), 2000);
});

test('the line says what is looked for, and offline when the browser is', () => {
  assert.equal(signalLine({ tries: 1, seconds: 0.4 }), 'searching for nearest Aesthetic.Computer server...');
  assert.equal(signalLine({ tries: 4, seconds: 12.9 }), 'searching for nearest Aesthetic.Computer server..., try 4, 12 s');
  assert.equal(signalLine({ tries: 40, seconds: 190 }), 'searching for nearest Aesthetic.Computer server..., try 40, 3 min');
  assert.equal(signalLine({ online: false, tries: 3, seconds: 9 }), 'offline, waiting for a network');
  assert.ok(!/NaN|undefined/.test(signalLine({ seconds: NaN, tries: undefined })));
});

test('the screen is whole rectangles inside a television\'s budget, the same for the same moment', () => {
  for (const [W, H, unit] of [[640, 360, 1], [480, 300, 1], [1920, 1080, 3], [180, 320, 1]]) {
    let most = 0;
    for (let now = 0; now < 20000; now += 331) {
      const f = noSignalFrame({ W, H, unit, now: 50000 + now, since: 50000, line: 'searching for nearest Aesthetic.Computer server...' });
      assert.equal(f.rects.length % 5, 0);
      assert.ok(f.rects.every(Number.isFinite));
      most = Math.max(most, f.rects.length / 5);
      assert.deepEqual(f.words.map(w => w.text).join(' ').replace(/ +/g, ' '), 'no signal searching for nearest Aesthetic . Computer server ...');
      assert.deepEqual(noSignalFrame({ W, H, unit, now: 50000 + now, since: 50000, line: 'searching for nearest Aesthetic.Computer server...' }), f);
    }
    assert.ok(most < 900, `${W}x${H}: ${most} rectangles`);
  }
});

test('motion reduced: the mark stands still and whole, with thin static', () => {
  const at = (now) => noSignalFrame({ W: 640, H: 360, now, since: 0, mild: true, line: 'x' });
  const a = at(1000), b = at(1100), later = at(9000);
  assert.equal(a.key, b.key); // (four pictures a second, not thirty)
  const big = (f) => { const out = []; for (let i = 0; i < f.rects.length; i += 5) if (f.rects[i + 3] > 1) out.push(f.rects.slice(i, i + 5).join()); return out; };
  assert.deepEqual(big(a), big(later)); // (the mark and its axes: nothing torn, fallen or walking)
  assert.ok(a.rects.length / 5 < 300);
});

test('recovery fades one continuous layer, and nothing at all with motion reduced', () => {
  const cut = (k, mild = false) => noSignalFrame({ W: 640, H: 360, now: 7, cut: k, mild });
  for (const t of [0, .25, .5, .75]) {
    assert.equal(cut(t).rects.length, 5);
    assert.deepEqual(cut(t).rects.slice(0,4), [0,0,640,360]);
    assert.ok(signalOpacity(t) > signalOpacity(t+.25));
  }
  assert.equal(cut(0).words.length, 0);
  assert.equal(cut(1).rects.length, 0);
  assert.equal(cut(0.2, true).rects.length, 0);
});

test('room distortion is mild, eases back to zero and respects reduced motion', () => {
  const strength = signalStrength();
  assert.equal(strength(0, 0), 0);
  assert.equal(strength(.5, 3000), .1);
  assert.equal(strength(1, 6000), .2);
  assert.equal(strength(0, 6100), .2);
  assert.equal(strength(0, 6100 + SIGNAL.cut/2), .1);
  assert.equal(strength(0, 6100 + SIGNAL.cut), 0);
  assert.equal(strength(1, 7200, true), 0);
});
