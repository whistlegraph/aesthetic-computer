import test from 'node:test';
import assert from 'node:assert/strict';
import { towerMapRaster, towerMapSlice, drawTowerMap } from '../hud.mjs';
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

function paint(panes, data = scene, density = 1, dpr = 1) {
  const displayW = Math.round(display.width * dpr);
  const pixels = new Int32Array(displayW * Math.round(display.height * dpr)).fill(-1);
  for (const [pane, scale] of panes) {
    const raster = towerMapRaster(display.width, display.height, pane, density, dpr, panes.length);
    const hudW = pane.width * scale, hudH = pane.height * scale;
    const slice = towerMapSlice(display.width, display.height, pane, hudW, hudH, 8, raster);
    if (!slice) continue;
    drawTowerMap(slice, data, 12, seatColor, picture, (x, y, w, h, color) => {
      const l = raster.left + x * raster.width / hudW, t = raster.top + y * raster.height / hudH;
      const r = l + w * raster.width / hudW, b = t + h * raster.height / hudH;
      assert.ok(l >= raster.left && t >= raster.top && r <= raster.left + raster.width + 1e-8 && b <= raster.top + raster.height + 1e-8);
      for (const edge of [l, t, r, b]) assert.ok(Math.abs(edge - Math.round(edge)) < 1e-7, 'integer physical edge');

      for (let row = Math.ceil(t - .5); row < b - .5; row++) {
        for (let col = Math.ceil(l - .5); col < r - .5; col++) pixels[row * displayW + col] = color;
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
  for (const [density, dpr] of [[1.875, 1], [2.5, 1.25], [2, 1.5], [1.875, 2], [.5, 3]]) {
    const reference = paint([[display, 1]], scene, density, dpr);
    assert.deepEqual(paint([[left, .5], [right, .8]], scene, density, dpr), reference);
    assert.deepEqual(paint([[left, .5], [top, .7], [bottom, .9]], scene, density, dpr), reference);
  }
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

test('larger displays add map cells while a marker pixel stays one HUD pixel', () => {
  const measure = (w,h) => {
    const pane = {left:0,top:0,width:w,height:h};
    const raster = towerMapRaster(w,h,pane,1.875,2,1);
    return towerMapSlice(w,h,pane,raster.targetW,raster.targetH,8,raster);
  };
  const small = measure(1280,720), large = measure(1920,1080);
  assert.equal(small.dx, 1);
  assert.equal(large.dx, 1);
  assert.ok(large.side > small.side);
  const ff1 = towerMapRaster(1920,1080,{left:960,top:0,width:960,height:540},3,1,3);
  assert.deepEqual([ff1.targetW,ff1.targetH,ff1.displayW,ff1.displayH], [320,180,640,360]);
});
