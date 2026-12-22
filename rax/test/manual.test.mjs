import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRaxServer } from '../server.mjs';

test('the mounted Rax server serves the same current and retired schemes as readable HTML and JSON', async t => {
  const app = createRaxServer({ prefix: '/rax', listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = new URL(`http://127.0.0.1:${app.server.address().port}/rax/`);
  const [guide, index] = await Promise.all(['manual', 'manual.json'].map(path => fetch(new URL(path, base))));
  assert.equal(guide.status, 200);
  const decree = await fetch(new URL('io', base));
  assert.equal(decree.status, 200);
  const controls = await decree.text();
  assert.match(controls, /Rax IO Decree/);
  assert.ok(controls.includes('Use a Gib sample</th><td>Aim + X or RT</td><td>Click or aim + F or E'));
  assert.ok(controls.includes('Move menu focus</th><td>D-pad or left stick'));
  assert.ok(controls.includes('Select a menu item</th><td>A or R3'));
  for (const device of ['Xbox', 'Phone', 'Tablet']) assert.ok(controls.includes('<figcaption>' + device + '</figcaption>'));
  assert.equal(controls.match(/<use href="#touch-use"/g)?.length, 4); // On foot, show the hand in both diagrams and keys.
  assert.match(controls, /Jump off<\/th><td>Click L3/);
  assert.equal(controls.match(/<use href="#touch-jump-off"/g)?.length, 4); // Two screens and two keys.
  assert.doesNotMatch(controls, />off</i);
  assert.match(controls, /How to Change This Decree/);
  assert.equal(index.headers.get('access-control-allow-origin'), '*');
  const html = await guide.text();
  const { sections } = await index.json();
  assert.match(html, /swim through the blue ring/);
  assert.match(html, /move forward through the red ring/);
  assert.match(html, /past the three tables/);
  assert.match(html, /16 banked bops once for all five colors/);
  assert.match(controls, /Sunglasses/);
  assert.ok(html.includes('/shades off'));
  assert.match(html, /Drop through the .*rax bowl.* at the far end to return/);
  assert.match(html, /Choose options beside the item/);
  assert.match(html, /Select Subscribe or Get QR/);
  assert.match(html, /@handle and its colors/);
  assert.match(html, /Gib T/);
  assert.match(html, /Rocket Fight/);
  assert.match(html, /rax rocket-fight/);
  assert.match(html, /rax jungle-door[^<]*window[^<]*step through/);
  assert.match(html, /rax fungushead-door[^<]*empty hands[^<]*window behind you/);
  assert.match(html, /In solo play, press X or tap Drop to return the Rox/);
  assert.match(controls, /Start or join Rocket Fight at the southwest stone/);
  assert.match(html, /Choose a color and size/);
  assert.match(html, /Support AC for \$8 a month/);
  assert.doesNotMatch(html, /matte print|laptop sleeve/i);
  assert.match(html, /Hold C, Shift or Left Ctrl to duck/);
  assert.doesNotMatch(JSON.stringify(sections), /\bcrouch(?:es|ed|ing)?\b/i);
  const roof = sections.filter(s => s.room === 'origin');
  assert.deepEqual(roof.map(s => [s.id, s.status]), [['bowl', 'current'], ['balloons', 'current'], ['flying-heads', 'retired']]);
  for (const s of sections) {
    assert.ok(html.includes(`href="#${s.id}"`));
    assert.ok(html.includes(`<section id="${s.id}"><h2>${s.name}</h2>`));
  }
  assert.ok(sections.find(s => s.id === 'controls').rows.some(row => row[2].includes('RT')));
  assert.match(html, /acin_in\(/);
  assert.match(html, /rax\.walkTo\(/);
  assert.match(html, /rax:studio/);
  const css = await fetch(new URL(/href="([^"]+\.css)"/.exec(html)[1], guide.url));
  assert.equal(css.status, 200);
  const font = await fetch(new URL(/url\("([^"]+\.woff)"\)/.exec(await css.text())[1], css.url));
  assert.equal(font.status, 200);
  assert.equal(font.headers.get('content-type'), 'font/woff');
});
