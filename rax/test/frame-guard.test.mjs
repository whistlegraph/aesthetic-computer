import test from 'node:test';
import assert from 'node:assert/strict';
import { frameGuard } from '../frame-guard.mjs';

const make = () => {
  const said = [];
  const guard = frameGuard({
    shed: () => (said.push('shed'), 'the debugging layer'),
    recovered: ({ what }) => said.push(`recovered ${what}`),
    alert: (e) => said.push(`alert ${e.message}`),
    clear: () => said.push('clear'),
    shedAfter: 3, alertAfter: 6,
  });
  return { guard, said };
};
const boom = new Error('boom');

test('a few bad frames say nothing', () => {
  const { guard, said } = make();
  guard.failed(boom); guard.failed(boom); guard.ok();
  assert.deepEqual(said, []);
  assert.equal(guard.streak, 0);
});

test('a run sheds, and a good frame after says what was shed', () => {
  const { guard, said } = make();
  for (let i = 0; i < 3; i++) guard.failed(boom);
  guard.ok();
  assert.deepEqual(said, ['shed', 'recovered the debugging layer']);
});

test('a run that outlasts the shed alerts once, and a good frame clears it', () => {
  const { guard, said } = make();
  for (let i = 0; i < 20; i++) guard.failed(boom);
  assert.deepEqual(said, ['shed', 'alert boom']);
  guard.ok();
  assert.deepEqual(said, ['shed', 'alert boom', 'clear']);
});

test('only the first failure of a run, then one in 300, is logged', () => {
  const { guard } = make();
  const logged = Array.from({ length: 600 }, () => guard.failed(boom)).filter(Boolean).length;
  assert.equal(logged, 3);
});
