import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { serverFiles } from '../../lith/rax-build.mjs';
import { livePages } from '../live-pages.mjs';
import { liveModules } from '../browser-modules.mjs';
import { existsSync } from 'node:fs';

test('the deployment graph restarts simulation code and keeps replaceable views independent', () => {
  const process = new Set(serverFiles());
  const path = name => fileURLToPath(new URL('../' + name, import.meta.url));
  for (const file of ['match.mjs','world.mjs','server.mjs','scheme-handoff.mjs',
      'fair-play.mjs','competitive-view.mjs','court-review.mjs','ask-fleet.mjs',
      '../aesel/src/fleet-store.mjs','../aesel/src/fleet-queue.mjs'])
    assert.ok(process.has(path(file)), file);
  const optional = path('private/fair-play/select.mjs');
  assert.equal(process.has(optional),existsSync(optional));
  for (const file of ['client.mjs','view.mjs','release-follow.mjs','hud.mjs','textures.mjs',
      'prompt-layer.mjs','account.mjs',...liveModules])
    assert.ok(!process.has(path(file)), file);
  for (const file of ['browser-modules.mjs','manual.mjs','map.mjs','native-live.mjs','native-scene.mjs']) {
    const source = path(file);
    // No dependency can be cached in the old module graph without also
    // being included in the hash that triggers a process change.
    assert.deepEqual(serverFiles(source).filter(dep => !process.has(dep)), [source]);
  }
});

test('a browser catalog cannot publish private code, review tools or score authorities', async t => {
  const root = await mkdtemp(join(tmpdir(), 'rax-catalog-'));
  t.after(() => rm(root, { recursive:true, force:true }));
  const pages = livePages(root, () => {});
  const write = async name => {
    const modules = ['client','view','release-catalog','release-notice',name];
    await writeFile(join(root,'browser-modules.mjs'),
      'export const browserModules='+JSON.stringify(modules)+', liveModules=[];');
    return pages.modules(m=>m.browserModules.at(-1));
  };
  assert.equal(await write('private/fair-play/select'),null);
  assert.equal(await write('pieces/rail-rules'),'pieces/rail-rules');
  for (const name of ['fair-play','private/other','bin/court-review','court-review','match','scores','rail-room',
      'agent-lane','ask-fleet','aesel-queue','ask-runner','ask-audio'])
    assert.equal(await write(name),'pieces/rail-rules');
  assert.equal(await write('world'),'world');
});

test('stateless pages apply new bytes and keep the last usable version across bad edits', async t => {
  const root = await mkdtemp(join(tmpdir(), 'rax-pages-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const pages = livePages(root, () => {});
  const read = () => pages.scene(m => m.nativeScene());
  const write = body => writeFile(join(root,'native-scene.mjs'), body);
  assert.equal(await read(), null);
  const v1 = 'const scene = {}; export const nativeScene = () => scene;';
  await write(v1);
  const [one, two] = await Promise.all([read(), read()]);
  assert.ok(one);
  assert.equal(one, two);
  await write(v1);
  assert.equal(await read(), one);
  for (const broken of ['export const', 'export const wrongName = 1;', 'export function nativeScene() { throw Error(); }']) {
    await write(broken);
    assert.equal(await read(), one);
    assert.equal(await read(), one);
  }
  await write('export const nativeScene = () => "new";');
  assert.equal(await read(), 'new');
});
