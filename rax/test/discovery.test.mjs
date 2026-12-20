import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRaxServer } from '../server.mjs';

const origin = 'https://rax.ac/';
const pages = ['./', 'about', 'manual', 'io'];
const meta = (html, name) => html.match(new RegExp(`<meta (?:name|property)="${name}" content="([^"]+)"`))?.[1];

for (const prefix of ['', '/rax']) test(`discover Rax without JavaScript at ${prefix}/`, async t => {
  const app = createRaxServer({ prefix, listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = new URL(`http://127.0.0.1:${app.server.address().port}${prefix}/`);
  async function read(path) {
    const url = new URL(path, base);
    const [head, response] = await Promise.all([fetch(url, { method:'HEAD' }), fetch(url)]);
    assert.equal(head.status, 200, 'HEAD ' + path);
    assert.equal(await head.text(), '');
    assert.equal(head.headers.get('content-type'), response.headers.get('content-type'));
    assert.equal(response.status, 200, path);
    assert.doesNotMatch(response.headers.get('x-robots-tag') || '', /noindex/i);
    return response.text();
  }
  const [robots, map, summary, ...docs] = await Promise.all(
    ['robots.txt', 'sitemap.xml', 'llms.txt', ...pages].map(read));
  const proof = '9f20b9b1df25e2002d9e0508765cb73c';
  assert.equal(await read(proof + '.txt'), proof);
  assert.match(robots, /User-agent: \*\s+Allow: \/\s+Sitemap: https:\/\/rax.ac\/sitemap.xml/);
  const links = [...map.matchAll(/<loc>([^<]+)<\/loc>/g)].map(m => m[1]);
  assert.deepEqual(links, pages.map(path => new URL(path, origin).href));
  const titles = new Set(), descriptions = new Set();
  for (const [i, html] of docs.entries()) {
    assert.ok(html.includes('rel="canonical" href="' + links[i] + '"'));
    assert.ok(summary.includes('(' + links[i] + ')'));
    assert.doesNotMatch(html, /noindex|free multiplayer|virtual world|play (?:for )?free/i);
    const title = html.match(/<title>([^<]+)<\/title>/)?.[1];
    const desc = meta(html, 'description');
    assert.match(title, /Rax/);
    assert.ok(desc?.length);
    assert.equal(meta(html, 'og:url'), links[i]);
    assert.equal(meta(html, 'og:title'), title);
    assert.equal(meta(html, 'og:description'), desc);
    assert.match(meta(html, 'og:image'), /^https:\/\/assets\.aesthetic\.computer\/rax\/og\//);
    assert.match(html, /rel="icon"[^>]*sizes="96x96" href="\.\/favicon.png"/);
    assert.match(html, /rel="apple-touch-icon"[^>]*href="\.\/apple-touch-icon.png"/);
    titles.add(title);
    descriptions.add(desc);
  }
  assert.equal(titles.size, pages.length);
  assert.equal(descriptions.size, pages.length);
  const [home, guide, manual, controls] = docs;
  assert.match(home, /src="\.\/client\.mjs\?v=/);
  for (const path of ['./', '?embed=prompt', 'prompt', '~studio', 'spectate']) {
    const response = await fetch(new URL(path, base), { headers: { 'user-agent': 'Lightpanda/1.0' } });
    assert.equal(response.status, 200);
    assert.match(response.headers.get('vary'), /User-Agent/i);
    assert.equal(await response.text(), guide, 'Lightpanda reads the static guide at ' + path);
  }
  const data = html => JSON.parse(html.match(/application\/ld\+json">([^<]+)/)[1]);
  const graph = data(home)['@graph'];
  const site = graph.find(item => item['@type'] === 'WebSite');
  const game = graph.find(item => item['@type'].includes('VideoGame'));
  assert.equal(site.name, 'Rax');
  assert.equal(site.url, origin);
  assert.ok(site.alternateName.includes('Random Access XYZ'));
  assert.equal(game.isPartOf['@id'], site['@id']);
  assert.equal(game.url, origin);
  assert.equal(game.isAccessibleForFree, true);
  assert.equal(game.offers.price, '0');
  assert.equal(game.description, meta(home, 'description'));
  assert.equal(game.image, meta(home, 'og:image'));
  assert.equal(meta(home, 'twitter:title'), 'Rax · Random Access XYZ');
  assert.equal(meta(home, 'twitter:description'), game.description);
  assert.equal(meta(home, 'twitter:image'), game.image);
  assert.match(home, /<section id="rax-mirror"[^>]*>\s*<h1>Rax<\/h1>/);
  for (const path of pages.slice(1)) {
    assert.ok(home.includes('href="./' + path + '"'));
    const slash = new URL(path + '/', base);
    const response = await fetch(slash, {redirect:'manual'});
    assert.equal(response.status, 308);
    assert.equal(new URL(response.headers.get('location'), slash).href, new URL(path, base).href);
  }
  for (const html of [guide, manual, controls]) assert.ok(html.includes('href="./"'));
  assert.match(guide, /gold eye/);
  assert.doesNotMatch(guide.replace(/<script type="application\/ld\+json">[^<]+<\/script>/g, ''), /<script/i);
  const trailer = data(guide);
  assert.equal(trailer['@type'], 'VideoObject');
  assert.equal(trailer.contentUrl, meta(home, 'og:video'));
  assert.ok(guide.includes('src="' + trailer.contentUrl + '"'));
  assert.ok(guide.includes('poster="' + trailer.thumbnailUrl + '"'));
  for (const id of ['skate', 'raxball', 'obby']) {
    assert.ok(guide.includes('href="./manual#' + id + '"'));
    assert.ok(manual.includes('id="' + id + '"'));
  }
  assert.match(manual, /href="\.\/about"/);
  assert.match(controls, /href="\.\/manual"/);
  for (const [path, size] of [['favicon.png',96],['favicon.ico',96],['apple-touch-icon.png',180]]) {
    const icon = await fetch(new URL(path, base));
    assert.equal(icon.headers.get('content-type'), 'image/png');
    const bytes = Buffer.from(await icon.arrayBuffer());
    assert.equal(bytes.readUInt32BE(16), size);
    assert.equal(bytes.readUInt32BE(20), size);
  }
});
