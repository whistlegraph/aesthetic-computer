import assert from 'node:assert/strict';
import test from 'node:test';
import { execFileSync } from 'node:child_process';
import { mkdtemp, mkdir, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { deployPiece } from '../src/deploy-piece.mjs';
import { releasePath } from '../src/release-path.mjs';

test('signed-in renderer releases use the canonical path and reject unrelated files', () => {
  assert.equal(releasePath('rax/hud-strokes.mjs'), '/rax/hud-strokes.mjs');
  assert.equal(releasePath('system/public/aesthetic.computer/disks/demo.mjs'), '/disks/demo.mjs');
  for (const file of ['rax/server.mjs', 'rax/bin/deploy.sh', 'rax/../rax/view.mjs', 'lith/webhook.sh']) {
    assert.equal(releasePath(file), null);
  }
});

test('a renderer commit ships through the account and verifies the live bytes', async t => {
  const cwd = await mkdtemp(join(tmpdir(), 'renderer-release-'));
  t.after(() => rm(cwd, { recursive: true, force: true }));
  const git = (...args) => execFileSync('git', ['-C', cwd, '-c', 'core.hooksPath=/dev/null', '-c', 'user.name=local tester', '-c', 'user.email=test@example.com', ...args], { stdio: 'pipe' });
  git('init', '-q');
  await mkdir(join(cwd, 'rax'));
  const file = join(cwd, 'rax/hud-strokes.mjs');
  await writeFile(file, '// before\n');
  git('add', '.'); git('commit', '-qm', 'base');
  const source = '// after\n';
  await writeFile(file, source); git('commit', '-qam', 'renderer change');
  const commit = 'a'.repeat(40);
  let live = '', served = source;
  const stages = [];
  t.mock.method(globalThis, 'fetch', async (url, options) => {
    if (url.endsWith('/api/aesel-deploy')) {
      assert.equal(options.headers.Authorization, 'Bearer test');
      const body = JSON.parse(options.body);
      if (body.action === 'push') assert.equal(body.files[0].source, source);
      else { assert.deepEqual(body, { action: 'deploy', commit }); live = commit; }
      return Response.json({ commit });
    }
    if (url.includes('/.commit-ref?')) return new Response(live);
    assert.equal(url, 'https://aesthetic.computer/rax/hud-strokes.mjs?release=' + commit);
    return new Response(served);
  });
  const options = { cwd, id: '', session: { token: () => 'test' }, onProgress: stage => stages.push(stage) };
  assert.equal(await deployPiece('HEAD', options), commit);
  assert.deepEqual(stages, ['check', 'push', 'deploy', 'verify', 'live']);
  served = 'stale';
  await assert.rejects(deployPiece('HEAD', options), /Served bytes differ/);
});
