import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { luau, review, slugs } from './titles.mjs';
import { mathBank as baked } from './kit/math-bank.mjs';
import { heard, line } from './say.mjs';

test('every listing passes review', () => {
  for (const slug of slugs()) assert.deepEqual(review(JSON.parse(readFileSync(new URL(`${slug}/title.json`, import.meta.url)))), []);
});
test('review catches links, missing keywords and long names', () => {
  const title = { name: 'x'.repeat(51), description: 'see rax.ac', keywords: ['math'] };
  assert.equal(review(title).length, 4);
  assert.deepEqual(review({ name: 'Math', description: '', keywords: ['math'] }, 'game:GetService("HttpService")'), ['the game points off Roblox']);
});
test('a line is sent as the room reads it, and its answer is read back', () => {
  assert.match(line('hello, room'), /^\d{13} [a-z0-9]+ hello, room$/);
  assert.equal(line('hi', 1000, 'a1b2'), '1000 a1b2 hi');
  assert.deepEqual(heard('a1b2 420 3'), { id: 'a1b2', late: 420, players: 3, built: 0, shown: true });
  assert.deepEqual(heard('a1b2 420 3 6 0'), { id: 'a1b2', late: 420, players: 3, built: 6, shown: false });
});
test('luau literals', () => assert.equal(luau({ a: [1, 'x"\n', true, null] }), '{["a"]={1,"x\\"\\n",true,nil}}'));

// The equations are rax's; work each one out again, by another route.
const sup = '⁰¹²³⁴⁵⁶⁷⁸⁹';
function value(line) {
  const js = line.replace(/Σ(\d+)/g, (_, k) => k * (+k + 1) / 2).replace(/∛(\d+)/g, 'Math.cbrt($1)').replace(/√(\d+)/g, 'Math.sqrt($1)')
    .replace(/(\d+)!/g, (_, k) => { let f = 1; for (let i = 2; i <= k; i++) f *= i; return f; })
    .replace(/[⁰¹²³⁴⁵⁶⁷⁸⁹]+/g, s => '**' + [...s].map(c => sup.indexOf(c)).join('')).replace(/×/g, '*').replace(/÷/g, '/').replace(/−/g, '-');
  return Function(`return ${js}`)();
}
test('every baked equation is true and explained', () => {
  const { questions, lessons, tiers } = baked();
  assert.ok(questions.length > 400);
  for (const q of questions) {
    assert.ok(Math.abs(value(q.line) - q.n) < 1e-9, `${q.line} = ${q.n}`);
    assert.ok(lessons[q.why], q.line);
  }
  for (const tier of tiers) assert.ok(tier.every(i => questions[i - 1]));
});
