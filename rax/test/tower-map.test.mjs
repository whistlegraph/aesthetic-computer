import test from 'node:test';
import assert from 'node:assert/strict';
import { towerMapSlice, drawTowerMap } from '../hud.mjs';
import { seatColor } from '../world.mjs';
import { ENEMIES } from '../enemies.mjs';
import { sourceFrame, sourceGeometry } from '../object-language.mjs';
import { profile } from '../profile.mjs';

const display = { left: 0, top: 0, width: 401, height: 241 };
const scene = {
  players: [{ x: -5, z: 5, alive: true, seat: 0, yaw: 0 }, { x: 5, z: -5, alive: true, seat: 1, yaw: 90 }],
  heads: [['head-1', -8, 1, 0, 0, 'kite'], ['head-2', 8, 1, 3, 0, 'bell']],
  items: [{ kind: 'shoot', rail: 1, holder: -1, x: 0, z: 0 }],
};
const picture = (kind, stage) => {
  const e = ENEMIES[kind], source = e.stages?.[stage]?.body || e.face || e.body;
  return profile(sourceFrame(sourceGeometry({ source }), 0).vertices, { cols: 10, rows: 10 }).pixels;
};

function paint(panes, data = scene) {
  const pixels = new Int32Array(display.width * display.height).fill(-1);
  for (const [pane, scale] of panes) {
    const slice = towerMapSlice(display.width, display.height, pane, pane.width * scale, pane.height * scale, 8);
    if (!slice) continue;
    drawTowerMap(slice, data, 12, seatColor, picture, (x, y, w, h, color) => {
      const l = pane.left + x / scale, t = pane.top + y / scale;
      const r = l + w / scale, b = t + h / scale;
      assert.ok(l >= pane.left && t >= pane.top && r <= pane.left + pane.width + 1e-8 && b <= pane.top + pane.height + 1e-8);
      for (let row = Math.ceil(t - .5); row < b - .5; row++) {
        for (let col = Math.ceil(l - .5); col < r - .5; col++) pixels[row * display.width + col] = color;
      }
    });
  }
  return pixels;
}

test('two or three native viewports reproduce one display-centered map across the seam', () => {
  const left = { ...display, width: 200.5 };
  const right = { ...display, width: 200.5, left: 200.5 };
  const top = { ...right, height: 120.5 }, bottom = { ...top, top: 120.5 };
  const solo = paint([[display, 1]]);
  assert.deepEqual(paint([[left, .5], [right, .8]]), solo);
  assert.deepEqual(paint([[left, .5], [top, .7], [bottom, .9]]), solo);
  assert.equal(towerMapSlice(401, 241, bottom, 150, 100, 8), null);
  assert.ok(solo.includes(0x41f8f9), 'cyan railgun rails');
  for (const kind of ['kite', 'bell']) {
    const inks = new Set(picture(kind, 0));
    assert.ok([...inks].filter(c => c >= 0 && solo.includes(c)).length >= 2, kind + ' retains its profile colors');
  }
});

test('north is up and live movement changes the map on the next draw', () => {
  const panes = [[display, 1]], first = paint(panes);
  const a = first.indexOf(seatColor(0)), b = first.indexOf(seatColor(1));
  assert.ok(a > 0 && b > 0 && a % display.width < b % display.width && a < b);
  const next = paint(panes, { ...scene, players: [{ ...scene.players[0], x: 6, z: -5 }, { ...scene.players[1], alive: false }],
    items: [{ ...scene.items[0], away: true }] });
  assert.ok(next.indexOf(seatColor(0)) > a);
  assert.ok(!next.includes(seatColor(1)) && !next.includes(0x41f8f9));
});
