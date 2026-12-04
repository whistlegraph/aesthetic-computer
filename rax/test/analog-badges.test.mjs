import assert from 'node:assert/strict';
import test from 'node:test';
import { Controller } from '../controller.mjs';

test('HUD samples the calibrated physical sticks before gait or look curves and keeps both trigger pressures', () => {
  const controller = new Controller();
  const pad = {
    index: 0,
    id: 'Xbox Controller',
    mapping: 'standard',
    connected: true,
    axes: [0, 0, 0, 0],
    buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })),
  };
  controller.sample([pad], true);
  pad.axes = [0.012, -0.01, 0.01, 0.005];
  const rest = controller.sample([pad], true).analog;
  assert.deepEqual(rest, { LS: [0, 0], RS: [0, 0], LT: 0, RT: 0 });
  pad.axes = [0.5, -0.35, -0.45, 0.55];
  pad.buttons[6].value = 0.28;
  pad.buttons[7].value = 0.72;
  const reading = controller.sample([pad], true);
  assert(reading.analog.LS[0] > 0 && reading.analog.LS[1] < 0);
  assert(
    reading.analog.RS[0] < reading.lookX &&
      reading.analog.RS[1] > reading.lookY,
  );
  assert.deepEqual([reading.analog.LT, reading.analog.RT], [0.28, 0.72]);
  assert.equal(controller.sample([], true).analog, null);
});
