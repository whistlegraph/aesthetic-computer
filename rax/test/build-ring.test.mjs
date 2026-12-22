import test from 'node:test';
import assert from 'node:assert/strict';
import { homedir } from 'node:os';
import { Radial, THINGS, CATEGORIES, CHANGES, radialSlots, ringGeometry } from '../radial.mjs';
import { devEntries, redact } from '../dev-log.mjs';
import { TouchPad, touchButtons, HOLD_MS, TOUCH_LOOK_GAIN } from '../touch.mjs';
import { compactQr, drawQr, hudLayout, joinCode } from '../hud.mjs';

test('the ring composes a new object from a thing and its traits', () => {
  const r = new Radial();
  r.begin();
  assert.deepEqual(r.items, CATEGORIES);
  r.pick(CATEGORIES.indexOf('play'));
  assert.equal(r.title, 'PLAY');
  r.back();
  assert.equal(r.category, null);
  r.pick(CATEGORIES.indexOf('play'));
  assert.deepEqual(r.items, THINGS);
  assert.equal(r.point(0, 1), 0); // straight up is the first slice
  assert.equal(r.point(1, 0), 2); // a quarter turn clockwise of eight
  assert.equal(r.point(0.1, 0.1), -1); // the middle selects nothing
  r.pick(THINGS.indexOf('a ramp'));
  assert.equal(r.text(), 'a ramp');
  r.pick(r.items.indexOf('red'));
  r.pick(r.items.indexOf('spinning'));
  assert.equal(r.text(), 'a red spinning ramp');
  assert.ok(!r.items.includes('red'));
  r.back();
  assert.equal(r.text(), 'a red ramp');
});

test('the ring edits an owned object with changes', () => {
  const r = new Radial();
  r.begin({ id: 'o', version: 2, geometry: { name: 'Car' } });
  assert.equal(r.title, 'Car V2');
  r.pick(CHANGES.indexOf('add wheels'));
  r.pick(r.items.indexOf('make it spin'));
  assert.equal(r.text(), 'add wheels, make it spin');
  assert.equal(radialSlots(8).length, 8);
});

test('dev log keeps notes and tool summaries, redacted', () => {
  const claude = JSON.stringify({
    type: 'assistant',
    message: {
      content: [
        { type: 'text', text: 'Shrinking the QR now. It was too big.' },
        { type: 'tool_use', name: 'Edit', input: { file_path: `${homedir()}/x/rax/hud.mjs` } },
        { type: 'tool_use', name: 'Bash', input: { command: 'ls', description: 'List files' } },
      ],
    },
  });
  assert.deepEqual(devEntries(claude), [
    { kind: 'say', text: 'Shrinking the QR now.', detail: [] },
    { kind: 'do', text: 'EDIT hud.mjs', detail: [] },
    { kind: 'do', text: 'RUN List files', detail: ['$ ls'] },
  ]);
  const codex = JSON.stringify({
    type: 'response_item',
    payload: { type: 'custom_tool_call', input: '*** Begin Patch\n*** Update File: /Users/jas/a/rax/view.mjs\n' },
  });
  assert.deepEqual(devEntries(codex), [{ kind: 'do', text: 'EDIT view.mjs', detail: [] }]);
  assert.deepEqual(devEntries('{"type":"user"}'), []);
  assert.deepEqual(devEntries('not json'), []);
  const secret = redact(`token=abc123 at /Users/jas/x sk-ant-REDACTEDREDACTED ${'a'.repeat(40)}`);
  assert.ok(!secret.includes('abc123') && !secret.includes('/Users/jas') && !secret.includes('aaaa'));
  assert.ok(!secret.includes('REDACTEDREDACTED'));
});

test('touch: left thumb moves and right thumb looks. A tap or a hold gives no walking order', () => {
  const t = new TouchPad('sticks');
  t.down({ pointerId: 1, clientX: 100, clientY: 500 }, 800, 600, 0);
  t.move({ pointerId: 1, clientX: 100, clientY: 300 }, 800, 600);
  const moved = t.sample(800, 600, 10);
  assert.ok(moved.fwd > 0.99 && Math.abs(moved.right) < 0.01);
  t.down({ pointerId: 2, clientX: 600, clientY: 300 }, 800, 600, 20);
  t.up({ pointerId: 2, clientX: 600, clientY: 300 }, 120);
  assert.deepEqual(t.sample(800, 600, 130).events, []);
  t.down({ pointerId: 3, clientX: 600, clientY: 300 }, 800, 600, 200);
  assert.deepEqual(t.sample(800, 600, 700).events, []);
  t.up({ pointerId: 3, clientX: 600, clientY: 300 }, 800);
  t.down({ pointerId: 4, clientX: 600, clientY: 300 }, 800, 600, 900);
  t.move({ pointerId: 4, clientX: 650, clientY: 310 }, 800, 600);
  const look = t.sample(800, 600, 910);
  assert.equal(look.dx, 50);
  assert.equal(look.dy, 10);
});

test('the play surface takes gestures all the way to the bottom corners; editor controls take taps', () => {
  for (const [w, h] of [[390, 844], [844, 390], [1024, 768]]) {
    const t = new TouchPad('sticks'), buttons = touchButtons('play', w, h);
    assert.deepEqual(buttons, []);
    t.down({ pointerId: 1, clientX: 25, clientY: h - 25 }, w, h, 0, false, buttons);
    assert.equal(t.stick?.id, 1, 'the first finger walks, from the bottom left corner');
    t.down({ pointerId: 3, clientX: w - 25, clientY: h - 25 }, w, h, 0, false, buttons);
    t.move({ pointerId: 3, clientX: w - 45, clientY: h - 25 }, w, h);
    assert.equal(t.sample(w, h, 10).dx, -20, 'the second looks, from the bottom right');
    const other = new TouchPad('sticks');
    other.down({ pointerId: 1, clientX: w - 25, clientY: h - 25 }, w, h, 0, false, buttons);
    assert.equal(other.look?.id, 1, 'right thumb can look first');
    assert.equal(other.stick,null);
    const typing = touchButtons('typing', w, h * 0.55, { context: [{ name: 'ring' }] });
    assert.deepEqual(typing.map(b => b.name), ['send', 'cancel', 'ring']);
    assert.ok(typing.every(b => b.x >= 0 && b.y + b.h <= h * 0.55));
    const send = typing[0], finger = { pointerId: 2, clientX: send.x + 5, clientY: send.y + 5 };
    assert.equal(t.down(finger, w, h, 20, false, typing).name, 'send');
    assert.equal(t.up(finger, 40).name, 'send');
    // 💬 Saying something: send at the right, clear at the left, both over the keyboard, with the line's room between them.
    const saying = touchButtons('saying', w, h * 0.55, { leftInset: 12 });
    assert.deepEqual(saying.map(b => [b.name, b.act ?? b.code]), [['send', 'Enter'], ['clear', 'clear']]);
    const [say, clear] = saying;
    assert.equal(clear.x, 22, 'clear stands in from the left edge and its inset');
    assert.ok(clear.y === say.y && say.y + say.h <= h * 0.55 && say.x + say.w <= w, 'one row, in view');
    assert.ok(say.x - (clear.x + clear.w) >= 120, 'a line can be typed between them');
  }
  assert.deepEqual(touchButtons('chalk', 390, 844).map(b => b.name), ['build', 'cancel', 'draw']);
});

test('the join code is a corner badge that a phone can read', () => {
  const cells = joinCode('https://lake-tea-journal-bureau.trycloudflare.com/?room=studio');
  const span = cells.length + 4;
  // A 1x buffer (a narrow browser window, a phone): three screen pixels per
  // module and at least two per HUD unit, never past half the short side.
  for (const [w, h] of [[700, 757], [960, 540], [390, 844], [480, 270]]) {
    const { qrSize, module, unit } = hudLayout(w, h, cells, 1);
    assert.ok(qrSize <= Math.min(w, h) / 2, `${w}x${h}: ${qrSize}`);
    assert.ok(module >= Math.min(3, Math.floor(Math.min(w, h) / 2 / span)), `${w}x${h}: module ${module}`);
    assert.equal(unit, 1, `${w}x${h}: a HUD unit is one of the world's pixels`);
  }
  // A 2x buffer behind a 1280x720 window: the same screen sizes, half the units.
  const two = hudLayout(640, 360, cells, 2);
  assert.ok(two.module * 2 >= 3 && two.qrSize * 2 >= 3 * span, `2x: ${two.qrSize}`);
  assert.equal(two.unit, 1, `2x: unit ${two.unit}`);
  // The sizes stay a corner badge, not a panel, on a big 1x buffer.
  assert.ok(hudLayout(1024, 600, cells, 1).qrSize <= 600 * 0.3);
});

test('fullscreen leaves room for rounded corners and platform insets on the same HUD grid', () => {
  const normal=hudLayout(640,360,null,2), full=hudLayout(640,360,null,2,0,{x:0,y:40});
  assert.deepEqual([normal.safeX,normal.safeY],[4,4]);
  assert.deepEqual([full.safeX,full.safeY,full.unit],[13,24,normal.unit]);
});

test('compact HUD codes use the smallest whole grid module and keep one white module on every side', () => {
  const cells = joinCode('https://rax.ac/');
  for (const [css, dpr, pitch] of [[1, 1, 3], [1, 2, 2], [1.83, 2, 1], [3, 1, 1], [0.5, 2, 3]]) {
    const metrics = compactQr(cells, css, dpr);
    assert.equal(metrics.module, pitch);
    assert.equal(metrics.size, (cells.length + 2) * pitch);
    const boxes = [];
    drawQr((...args) => boxes.push(args), cells, 0, metrics.size, metrics);
    const [, , , w, h, white] = boxes.shift();
    assert.deepEqual([w, h, white], [metrics.size, metrics.size, 0xffffff]);
    for (const [x, y, , width, height] of boxes) {
      assert.ok(x >= pitch && y >= pitch);
      assert.ok(x + width <= w - pitch && y + height <= h - pitch);
    }
  }
});

test('the free cursor still distinguishes taps from swipes and holds', async () => {
  const { TAP_MS, TAP_PX } = await import('../touch.mjs');
  const t = new TouchPad('tap'), w = 844, h = 390;
  for (const [id, x] of [[1, 100], [2, 700]]) { // (either half of the screen)
    t.down({ pointerId: id, clientX: x, clientY: 200 }, w, h, 0);
    t.up({ pointerId: id, clientX: x, clientY: 200 }, TAP_MS - 10);
  }
  assert.deepEqual(t.sample(w, h, 0).events, [{ type: 'tap', x: 100, y: 200 }, { type: 'tap', x: 700, y: 200 }]);
  t.down({ pointerId: 3, clientX: 100, clientY: 200 }, w, h, 0);
  t.move({ pointerId: 3, clientX: 100 + TAP_PX + 5, clientY: 200 }, w, h);
  t.up({ pointerId: 3, clientX: 100, clientY: 200 }, 50);
  t.down({ pointerId: 4, clientX: 700, clientY: 200 }, w, h, 0);
  t.up({ pointerId: 4, clientX: 700, clientY: 200 }, TAP_MS + 50);
  assert.deepEqual(t.sample(w, h, 0).events, []);
});

test('tap scheme (2026-12-01): a drag looks, a tap orders, a hold runs, two fingers pinch', () => {
  const w = 390, h = 844, t = new TouchPad('tap');
  assert.equal(t.scheme, 'tap');
  t.down({ pointerId: 1, clientX: 200, clientY: 400 }, w, h, 0);
  t.move({ pointerId: 1, clientX: 240, clientY: 410 }, w, h);
  const look = t.sample(w, h, 20);
  assert.deepEqual([look.dx, look.dy, look.fwd, look.right], [40, 10, 0, 0], 'one finger dragged looks, and walks nowhere');
  t.up({ pointerId: 1, clientX: 240, clientY: 410 }, 60);
  assert.deepEqual(t.sample(w, h, 70).events, [], 'a drag is no tap');
  t.down({ pointerId: 2, clientX: 100, clientY: 600 }, w, h, 100);
  t.up({ pointerId: 2, clientX: 100, clientY: 600 }, 180);
  assert.deepEqual(t.sample(w, h, 190).events, [{ type: 'tap', x: 100, y: 600 }]);
  t.down({ pointerId: 3, clientX: 150, clientY: 500 }, w, h, 200);
  assert.equal(t.sample(w, h, 200 + HOLD_MS - 20).run, null, 'not yet a hold');
  assert.deepEqual(t.sample(w, h, 200 + HOLD_MS + 5).run, { x: 150, y: 500 }, 'held still: the body runs toward it');
  t.move({ pointerId: 3, clientX: 190, clientY: 480 }, w, h);
  const steer = t.sample(w, h, 600);
  assert.deepEqual([steer.run, steer.dx], [{ x: 190, y: 480 }, 0], 'slid, it steers and does not look');
  t.up({ pointerId: 3, clientX: 190, clientY: 480 }, 700);
  assert.deepEqual(t.sample(w, h, 710).events, [{ type: 'run-end' }]);
  t.down({ pointerId: 4, clientX: 150, clientY: 400 }, w, h, 800);
  t.down({ pointerId: 5, clientX: 250, clientY: 400 }, w, h, 810);
  t.move({ pointerId: 5, clientX: 350, clientY: 400 }, w, h);
  const pinch = t.sample(w, h, 820);
  assert.ok(Math.abs(pinch.zoom - Math.log(2)) < 1e-9, 'apart is +, as the log of how much');
  t.up({ pointerId: 4, clientX: 150, clientY: 400 }, 900);
  t.up({ pointerId: 5, clientX: 350, clientY: 400 }, 905);
  assert.deepEqual(t.sample(w, h, 910).events, [], 'a pinch lets go with no tap');
});

test('the stick a tap holds walks a body straight to the place, whichever way it looks', async () => {
  const { tapSteer } = await import('../touch.mjs');
  const { move, spawn } = await import('../world.mjs');
  for (const yaw of [0, 70, 200, 315]) {
    const to = { x: 3, z: -2 };
    let p = { ...spawn(0), x: 0, z: 0, yaw };
    for (let i = 0; i < 400 && Math.hypot(to.x - p.x, to.z - p.z) > 0.3; i++) p = move(p, { yaw, pitch: 0, buttons: 0, ...tapSteer(p, yaw, to) });
    assert.ok(Math.hypot(to.x - p.x, to.z - p.z) <= 0.3, `yaw ${yaw}: ended at ${p.x.toFixed(2)}, ${p.z.toFixed(2)}`);
  }
});

test('a 200 CSS pixel swipe turns 90 degrees, then stops without a tap or a run', () => {
  const pad = new TouchPad();
  const pointer = x => ({ pointerType: 'touch', pointerId: 1, clientX: x, clientY: 70 });
  pad.down(pointer(20), 390, 844, 0);
  pad.move(pointer(220), 390, 844);
  assert.equal(pad.sample(390, 844, 100).dx * TOUCH_LOOK_GAIN, 90);
  const still = pad.sample(390, 844, HOLD_MS + 10);
  assert.equal(still.dx, 0);
  assert.equal(still.run, null);
  pad.move(pointer(20), 390, 844);
  assert.equal(pad.sample(390, 844, HOLD_MS + 20).dx * TOUCH_LOOK_GAIN, -90);
  pad.up(pointer(20), HOLD_MS + 30);
  assert.equal(pad.state().look, null);
  assert.deepEqual(pad.sample(390, 844, HOLD_MS + 40).events, []);
});

test('the bowl offers KidLisp first and keeps code entry without a builder', () => {
  const r = new Radial();
  r.begin(null,true);
  assert.equal(r.items[0],'kidlisp');
  const {r:radius,ry}=ringGeometry(390,844,r.items.length);
  assert.ok(ry > radius);
  const landscape=ringGeometry(844,390,r.items.length);
  assert.equal(landscape.r,landscape.ry);
  assert.ok(r.items.includes('building'));
  assert.ok(!r.items.some(x=>['shoot','throw','poke'].includes(x)));
  assert.ok(r.pick(0));
  const choices = r.items;
  assert.ok(choices.includes('type $code') && choices.includes('$berz'));
  r.begin(null,true,true);
  assert.deepEqual(r.items,choices);
  assert.equal(r.title,'KIDLISP');
  r.close();
  r.begin();
  assert.deepEqual(r.items,CATEGORIES);
});
