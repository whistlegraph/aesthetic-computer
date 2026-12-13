import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRaxServer } from '../server.mjs';

test('a visitor without JavaScript can find the world, guide and manual under the AC mount', async t => {
  const app = createRaxServer({ prefix: '/rax', listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = new URL(`http://127.0.0.1:${app.server.address().port}/rax/`);
  async function read(path) {
    const response = await fetch(new URL(path, base));
    assert.equal(response.status, 200, path);
    assert.doesNotMatch(response.headers.get('x-robots-tag') || '', /noindex/i);
    return response.text();
  }
  const [robots, map, summary, home, guide, manual] = await Promise.all(
    ['robots.txt', 'sitemap.xml', 'llms.txt', './', 'about', 'manual'].map(read));
  const proof = '9f20b9b1df25e2002d9e0508765cb73c';
  assert.equal(await read(proof + '.txt'), proof);
  assert.match(robots, /User-agent: \*\s+Allow: \/\s+Sitemap: https:\/\/rax.ac\/sitemap.xml/);
  const links = [...map.matchAll(/<loc>([^<]+)<\/loc>/g)].map(m => m[1]);
  assert.deepEqual(links, ['https://rax.ac/', 'https://rax.ac/about', 'https://rax.ac/manual']);
  for (const [i, html] of [home, guide, manual].entries()) {
    assert.ok(html.includes('rel="canonical" href="' + links[i] + '"'));
    assert.ok(summary.includes('(' + links[i] + ')'));
    assert.doesNotMatch(html, /noindex/i);
    assert.match(html, /<meta name="description" content="[^"]*free/i);
  }
  const data = JSON.parse(home.match(/application\/ld\+json">([^<]+)/)[1]);
  assert.equal(data.url, links[0]);
  assert.equal(data.isAccessibleForFree, true);
  assert.equal(data.offers.price, '0');
  assert.match(home, /<title>Rax.*virtual world/i);
  assert.match(home, /<section id="rax-mirror"[^>]*>\s*<h1>Rax<\/h1>\s*<p>[^<]*free multiplayer 3D virtual world/);
  assert.match(home, /href="\.\/about"/);
  assert.match(guide, /href="\.\/manual"/);
  assert.match(guide, /href="\.\/">Play for free/);
  assert.match(guide, /guest drone/);
  assert.doesNotMatch(guide, /<script/i);
  assert.match(manual, /href="\.\/about"/);
});
