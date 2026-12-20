import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdir, mkdtemp, rename, rm, utimes, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pageBuild, watchReleases } from '../page-build.mjs';
import { liveModules } from '../browser-modules.mjs';
import { setTimeout as delay } from 'node:timers/promises';

test('release markers bypass the scan cache without broadcasting partial files or manual edits', {timeout:5000}, async t => {
  const base = await mkdtemp(join(tmpdir(), 'rax-install-'));
  const root = join(base,'rax'), site = join(base,'system/public');
  await mkdir(root);
  await mkdir(site, {recursive:true});
  const assets = new Map([['/', ['index.html']], ['/manual.mjs',['manual.mjs']], ['/hud-strips.mjs',['hud-strips.mjs']]]);
  for (const [name] of assets.values()) await writeFile(join(root,name),'before');
  const read = pageBuild(root, assets, () => 0, liveModules);
  const original = await read(), events = [];
  const stop = watchReleases(root, () => events.push(read(true)));
  t.after(async () => { stop(); await rm(base,{recursive:true,force:true}); });
  await writeFile(join(root,'manual.mjs'), 'new manual');
  const manual = await read(true);
  assert.equal(manual.build, original.build);
  assert.deepEqual(manual.live, original.live);
  assert.notEqual(manual.stamps['manual.mjs'], original.stamps['manual.mjs']);
  let before = manual;
  for (const [dir, name] of [[root,'.served'],[site,'.commit-ref'],[root,'.served']]) {
    await writeFile(join(root,'hud-strips.mjs'), name);
    const tmp = join(dir,'new-marker');
    await writeFile(tmp, 'ready');
    await delay(110);
    assert.equal(events.length, 0);
    assert.equal(await read(), before);
    await rename(tmp,join(dir,name));
    for (let n = 0; !events.length && n < 60; n++) await delay(20);
    assert.ok(events.length, name);
    const after = await events.shift();
    assert.equal(before.live.base, after.live.base);
    assert.notEqual(before.build, after.build);
    before = after;
  }
  stop();
  await writeFile(join(root,'.served'),'closed');
  await delay(120);
  assert.equal(events.length,0);
});

test('identical installs and server restarts keep the page and module addresses', async t => {
  const root = await mkdtemp(join(tmpdir(), 'rax-page-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const index = join(root, 'index.html'), client = join(root, 'client.mjs');
  await writeFile(index, 'page');
  await writeFile(client, 'old');
  const assets = new Map([['/', ['index.html']], ['/client.mjs', ['client.mjs']]]);
  let now = 0;
  const read = pageBuild(root, assets, () => now);
  const [first, parallel] = await Promise.all([read(), read()]);
  assert.equal(first, parallel);
  assert.ok(first.stamps['client.mjs']);
  await utimes(index, 100, 100);
  await utimes(client, 100, 100);
  now += 1100;
  assert.deepEqual(await read(), first);
  assert.deepEqual(await pageBuild(root, new Map([...assets].reverse()))(), first);
  const replacement = join(root, 'next.mjs');
  await writeFile(replacement, 'new');
  await utimes(replacement, 100, 100);
  await rename(replacement, client);
  now += 1100;
  const next = await read();
  assert.notEqual(next.build, first.build);
  assert.notEqual(next.stamps['client.mjs'], first.stamps['client.mjs']);
  await writeFile(index, 'PAGE');
  now += 1100;
  const last = await read();
  assert.notEqual(last.build, next.build);
  assert.deepEqual(last.stamps, next.stamps);
});

test('only supported visual edits leave the running page compatible', async t => {
  const root = await mkdtemp(join(tmpdir(), 'rax-live-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const assets = new Map([['/', ['index.html']], ['/view.mjs', ['view.mjs']], ['/lens-water.mjs', ['lens-water.mjs']]]);
  for (const [name] of assets.values()) await writeFile(join(root, name), 'old');
  let now = 0;
  const read = pageBuild(root, assets, () => now, liveModules);
  const before = await read();
  await writeFile(join(root, 'lens-water.mjs'), 'new water');
  now += 1100;
  const water = await read();
  assert.notEqual(water.build, before.build);
  assert.equal(water.live.base, before.live.base);
  assert.deepEqual(water.live.modules, { 'lens-water.mjs': water.stamps['lens-water.mjs'] });
  await writeFile(join(root, 'view.mjs'), 'new layout');
  now += 1100;
  const mixed = await read();
  assert.notEqual(mixed.live.base, water.live.base);
  await writeFile(join(root, 'index.html'), 'new page');
  now += 1100;
  assert.notEqual((await read()).live.base, mixed.live.base);
});

test('a refresh waits for a pause in walking, and for a minute at the most', async () => {
  const { movingThroughRelease, HOLD_MOVE_MS, HOLD_MOST_MS } = await import('../page-build.mjs');
  const arrived = 1_000_000;
  assert.equal(movingThroughRelease(arrived + 500, arrived, [arrived + 400]), true); // (someone is walking)
  assert.equal(movingThroughRelease(arrived + 500, arrived, [0, arrived - HOLD_MOVE_MS]), false); // (everyone has stood for three seconds)
  assert.equal(movingThroughRelease(arrived + 500, arrived, []), false); // (an empty room)
  assert.equal(movingThroughRelease(arrived - 1000, arrived, [arrived - 1100]), true); // (announced, not yet due)
  assert.equal(movingThroughRelease(arrived + HOLD_MOST_MS, arrived, [arrived + HOLD_MOST_MS - 1]), false); // (a minute on, it waits no longer)
  assert.equal(movingThroughRelease(5000, 0, [4999]), false); // (no release announced: walking holds nothing)
});
