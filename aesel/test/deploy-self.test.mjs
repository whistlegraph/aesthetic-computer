import assert from 'node:assert/strict';
import test from 'node:test';
import { createHash } from 'node:crypto';
import { mkdtemp, mkdir, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { deploySelf, changedFiles, isInstall, selfPath } from '../src/deploy-self.mjs';
import { codeFrom, ensureDevice, envelope, loadDevice } from '../src/device-key.mjs';
import { deviceCommand } from '../src/device-cli.mjs';
import { selfEditInstructions } from '../src/self-edit.mjs';

const blob = (text) => createHash('sha1').update('blob ' + Buffer.byteLength(text) + '\0').update(text).digest('hex');
async function install(t) {
  const dir = await mkdtemp(join(tmpdir(), 'aesel-install-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  await mkdir(join(dir, 'root/src'), { recursive: true });
  await writeFile(join(dir, 'root/install.json'), JSON.stringify({ version: '0.8.110', commit: 'b'.repeat(40) }));
  return { home: dir, root: join(dir, 'root') };
}

test('this machine keeps one key, private to the user, and signs with it', async (t) => {
  const { home } = await install(t);
  assert.equal(loadDevice({ home }), null);
  const device = ensureDevice({ home, label: 'choowee' });
  assert.deepEqual(ensureDevice({ home }), device, 'made once');
  assert.match(device.id, /^[a-f0-9]{64}$/); assert.equal(Buffer.from(device.publicKey, 'base64url').length, 32);
  const one = envelope('aesel-self-release', { a: 1 }, { device }), two = envelope('aesel-self-release', { a: 1 }, { device });
  assert.equal(one.payload, '{"a":1}'); assert.notEqual(one.device.nonce, two.device.nonce);
  assert.throws(() => envelope('aesel-self-release', {}, { device: null }), /aesel device/);
  assert.equal(codeFrom('https://aesthetic.computer/aesel/key.html#approve=abcdefghijklmnopqrstuv'), 'abcdefghijklmnopqrstuv');
  assert.equal(codeFrom('abcdefghijklmnopqrstuv\n'), 'abcdefghijklmnopqrstuv'); assert.equal(codeFrom('short'), '');
});

test('an install with edits releases them and waits until the manifest shows the release', async (t) => {
  const { home, root } = await install(t);
  const before = 'export const a = 1;\n', after = 'export const a = 2;\n';
  await writeFile(join(root, 'src/tui.mjs'), after);
  await writeFile(join(root, 'src/same.mjs'), before);
  const device = ensureDevice({ home, label: 'choowee' });
  const commit = 'c'.repeat(40), calls = [], stages = [];
  let live = { version: '0.8.110', commit: 'b'.repeat(40) };
  const fetch = async (url, options = {}) => {
    if (url.endsWith('/api/aesel-self-release')) {
      assert.equal(options.headers.Authorization, 'Bearer test');
      const body = JSON.parse(options.body);
      if (body.action === 'base') return Response.json({ commit: body.commit, files: { 'aesel/src/tui.mjs': blob(before), 'aesel/src/same.mjs': blob(before) } });
      assert.equal(body.device.id, device.id, 'release calls are signed by this machine');
      const payload = JSON.parse(body.payload); calls.push(payload);
      if (payload.action === 'push') return Response.json({ commit, version: '0.8.116' });
      live = { version: '0.8.116', commit };
      return Response.json({ commit, version: '0.8.116', purged: true });
    }
    assert.match(url, /\/aesel\.json\?release=/);
    return Response.json(live);
  };
  const done = await deploySelf('  a becomes two ', { session: { token: async () => 'test' }, root, fetch, device, wait: async () => {}, onProgress: (stage) => stages.push(stage) });
  assert.deepEqual(calls, [{ action: 'push', base: 'b'.repeat(40), title: 'a becomes two', files: [{ path: 'aesel/src/tui.mjs', before: blob(before), source: after }] }, { action: 'release', commit }]);
  assert.deepEqual(stages, ['check', 'edit', 'push', 'pack', 'verify', 'live']);
  assert.deepEqual([done.version, done.files, done.purged], ['0.8.116', ['aesel/src/tui.mjs'], true]);

  const args = { session: { token: async () => 'test' }, root, fetch, wait: async () => {} };
  await assert.rejects(deploySelf('x', { ...args, device: null }), /aesel device/);
  await assert.rejects(deploySelf(' ', { ...args, device }), /Say what changed/);
  await writeFile(join(root, 'src/tui.mjs'), before);
  await assert.rejects(deploySelf('x', { ...args, device }), /no edits to release/);
  await assert.rejects(deploySelf('x', { ...args, device, root: home }), /checkout, not an install/);
});

test('only real edits to text sources count', async (t) => {
  const { root } = await install(t);
  await mkdir(join(root, 'src/__pycache__'));
  for (const [name, text] of [['src/a.mjs', 'a\r\nb\r\n'], ['src/b.py', 'new\n'], ['src/.tui-built.mjs', 'x'], ['src/__pycache__/b.pyc', 'x'], ['src/c.orig', 'x'], ['src/d.mjs', 'has\0nul'], ['src/e.exe', 'x']]) await writeFile(join(root, name), text);
  assert.deepEqual(changedFiles(root, { 'aesel/src/a.mjs': blob('a\nb\n') }), [{ path: 'aesel/src/b.py', before: null, source: 'new\n' }]);
  assert.equal(selfPath('aesel/src/a.mjs'), true); assert.equal(selfPath('aesel/package.json'), false);
  assert.equal(isInstall(root), true);
});

test('aesel device asks, shows the link, and returns when approved', async (t) => {
  const lines = [], states = ['pending', 'enrolled'];
  const client = { request: async () => ({ state: 'pending', url: 'https://aesthetic.computer/aesel/key.html#approve=abcdefghijklmnopqrstuv' }), status: async () => ({ state: states.shift() }),
    approve: async (code) => ({ enrolled: 'ac0 ' + code }), list: async () => ({ devices: [{ _id: 'd'.repeat(64), state: 'enrolled', label: 'neo', approvedBy: 'lith' }], passkeys: [] }) };
  const options = { out: (line) => lines.push(line), client, wait: async () => {} };
  const home = process.env.HOME; process.env.HOME = (await install(t)).home; t.after(() => { process.env.HOME = home; });
  await deviceCommand([], options);
  const said = lines.join('\n');
  assert.match(said, /key\.html#approve=abcdefghijklmnopqrstuv/); assert.match(said, /aesel device approve abcdefghijklmnopqrstuv/); assert.match(said, /ac-deploy device abcdefghijklmnopqrstuv/); assert.match(said, /is enrolled\. Release/);
  lines.length = 0; await deviceCommand(['approve', 'https://aesthetic.computer/aesel/key.html#approve=abcdefghijklmnopqrstuv'], options);
  assert.deepEqual(lines, ['Enrolled ac0 abcdefghijklmnopqrstuv.']);
  lines.length = 0; await deviceCommand(['list'], options); assert.match(lines[0], /^machine  dddddddddddd  enrolled  neo/);
  await assert.rejects(deviceCommand(['nonsense'], options), /usage/);
});

test('the maintainer on an install with no checkout is told how to release from it', async (t) => {
  const { home, root } = await install(t);
  assert.equal(selfEditInstructions(home, root, { home }), '', 'nobody else hears of it');
  const told = selfEditInstructions(home, root, { home, maintainer: true });
  assert.match(told, /aesel deploy self/); assert.match(told, /aesel device request/); assert.ok(told.includes(root));
});
