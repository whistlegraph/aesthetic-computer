import test from 'node:test';
import assert from 'node:assert/strict';
import { Trampoline, trampolineContact, TRAMPOLINE, TOWER_TRAMPOLINE, BOWL_TRAMPOLINE, TRAMPOLINE_TIMING } from '../trampoline.mjs';
import { trampolineCombo, trickEndLines } from '../trick-hud.mjs';
import { bounceStreak, trickWatch, TRICK_GAMES } from '../trick-calls.mjs';

for (const [name, mat] of [['square', TRAMPOLINE], ['tower', TOWER_TRAMPOLINE], ['bowl', BOWL_TRAMPOLINE]]) {
  test(`${name} counts center, partial and rim releases independently of clean streak`, () => {
    const bed = new Trampoline([], mat);
    const eye = 1.6, top = mat.height + eye;
    let p = { alive: true, x: mat.x, z: mat.z, y: top, vy: 0, onGround: true };
    let tick = 0, count = 0;
    const calls = [], placed = [], seat = { player: p };
    const watch = trickWatch((_, game, n) => { placed.push([game, n]); });
    function step(changes = {}) {
      const next = { ...p, ...changes };
      trampolineContact(bed, p, next, { buttons: 0 }, eye, eye, 1 / 60, ++tick);
      p = next;
      seat.player = p;
      calls.push(...watch([seat]));
      return p.trampolineBeat;
    }
    function rebound(radius, result, streak) {
      // Use the same incoming speed on every landing to isolate the launch bonus.
      p = { ...p, trampoline: undefined, x: mat.x + radius * mat.half, y: top + .1, vy: -12, onGround: false };
      const release = mat.release ?? TRAMPOLINE_TIMING.release;
      for (let i = 1; i < release; i++) {
        const beat = step({ y: top });
        assert.equal(beat.phase, 'compress');
        assert.equal(beat.rebounds, count);
        assert.equal(trampolineCombo(p), count ? 'x' + count : null);
      }
      const beat = step();
      assert.equal(beat.phase, 'rise');
      assert.equal(beat.result, result);
      assert.equal(beat.rebounds, ++count);
      assert.equal(bounceStreak(p), streak);
      assert.equal(trampolineCombo(p), 'x' + count);
      const speed = p.vy;
      for (const vy of [4, -4]) {
        const flight = step({ y: top + 1, vy });
        assert.equal(flight.phase, vy > 0 ? 'rise' : 'fall');
        assert.equal(flight.rebounds, count);
        assert.equal(trampolineCombo(p), 'x' + count);
      }
      return speed;
    }
    assert.equal(step().rebounds, 0);
    assert.equal(trampolineCombo(p), null);
    const first = rebound(0, 'good', 1);
    const second = rebound(0, 'good', 2);
    assert.ok(Math.abs(second - first - .6) < 1e-9);
    const partial = rebound(.5, 'partial', 0);
    const rim = rebound(.99, 'miss', 0);
    assert.ok(first > partial && partial > rim);
    assert.ok(Math.abs(rim - 12 * (.55 + .32 * .01)) < 1e-9);
    assert.equal(rebound(0, 'good', 1), first);
    p.vy = -1;
    assert.equal(step({ y: top }).phase, 'ready');
    assert.equal(p.trampolineBeat.rebounds, 0);
    assert.equal(trampolineCombo(p), null);
    count = 0;
    rebound(.99, 'miss', 0);
    assert.equal(step({ x: mat.x + mat.half + .1 }), undefined);
    assert.equal(trampolineCombo(p), null);
    assert.deepEqual(calls.filter(c => c.kind === 'count').map(c => c.keys[0]),
      ['n-1', 'n-2', 'n-3', 'n-4', 'n-5', 'n-1']);
    assert.deepEqual(placed, [['bounce', 2]], 'only consecutive clean landings place');
    const end = calls.find(c => c.kind === 'end');
    assert.deepEqual(end.keys, [], 'do not sing an old total over a live rebound');
    assert.equal(trickEndLines(end, TRICK_GAMES).summary, 'x2 clean bounces');
  });
}
