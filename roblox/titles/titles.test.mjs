import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { GHOSTS, luau, review, slugs } from './titles.mjs';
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
test('one file of one game may name one address, and nothing else may (2027-01-01, @jeffrey, ghosts)', () => {
  const title = { name: 'Math', description: '', keywords: ['math'] }, off = ['the game points off Roblox'];
  const asks = `local Web = game:GetService("HttpService")\nWeb:RequestAsync({ Url = ${GHOSTS.address} })`;
  assert.equal(GHOSTS.file, 'rax/src/server/Ghosts.luau');
  assert.equal(GHOSTS.address, '"https://rax.ac/ghosts"');
  assert.deepEqual(review(title, { [GHOSTS.file]: asks, 'rax/src/client/Hud.luau': 'local hud = {}' }), []);
  // Every other file is judged as before, whatever it is called and wherever it is.
  for (const file of ['rax/src/client/Ghosts.luau', 'rax/src/server/Pulse.luau', 'rax/src/shared/Ghosts.luau', 'rax/src/server/ghosts.luau', 'kit/Ghosts.luau', 'math-jump/src/server/Ghosts.luau', 'src/server/Ghosts.luau'])
    for (const bad of [asks, 'game:GetService("HttpService")', `local at = ${GHOSTS.address}`, '-- see rax.ac', '-- www.roblox.com', '-- aesthetic.computer', 'local at = "http://example.com"'])
      assert.deepEqual(review(title, { [GHOSTS.file]: asks, [file]: bad }), off, `${file}: ${bad}`);
  assert.deepEqual(review(title, asks), off, 'and so is source given as one text');
  // In that file: the one address, whole and once.
  for (const more of ['local other = "https://example.com/ghosts"', 'local other = "http://rax.ac/ghosts"', '-- posts to rax.ac', '-- https://rax.ac/ghosts', `local again = ${GHOSTS.address}`,
    'local other = "https://rax.ac/ghosts/more"', 'local other = "https://rax.ac/ghosts?who=ada"', 'local other = "https://rax.ac/people"', '-- www.rax.example', '-- aesthetic.computer/rax', "local other = 'https://rax.ac/ghosts'"])
    assert.deepEqual(review(title, { [GHOSTS.file]: `${asks}\n${more}` }), off, more);
  assert.deepEqual(review(title, { [GHOSTS.file]: asks.replace(GHOSTS.address, '"https://rax.ac/ghostly"') }), off, 'an address near it is another address');
  // The game's own files, as they stand.
  const read = file => readFileSync(new URL(file, import.meta.url), 'utf8');
  assert.deepEqual(review(title, { [GHOSTS.file]: read(GHOSTS.file), 'rax/src/client/Ghosts.luau': read('rax/src/client/Ghosts.luau') }), []);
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
