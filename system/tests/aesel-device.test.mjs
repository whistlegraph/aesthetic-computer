// Device keys, passkeys and the no-checkout Aesel release, end to end against
// an in-memory store and real git repositories.
import assert from 'node:assert/strict';
import test from 'node:test';
import { createHash, createSign, generateKeyPairSync, randomBytes } from 'node:crypto';
import { execFileSync } from 'node:child_process';
import { mkdtemp, mkdir, readFile, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { RP_ID, verifyEnvelope } from '../backend/aesel-device.mjs';
import { createHandler as devicesHandler } from '../netlify/functions/aesel-devices.mjs';
import { createHandler as releaseHandler, createRelease, selfPath, TRAILER } from '../netlify/functions/aesel-self-release.mjs';
import { ensureDevice, envelope } from '../../aesel/src/device-key.mjs';
import { changedFiles } from '../../aesel/src/deploy-self.mjs';

const sha256 = (bytes) => createHash('sha256').update(bytes).digest();
const b64u = (bytes) => Buffer.from(bytes).toString('base64url');

// ── a store that behaves like the few MongoDB calls the endpoints make ──
function collection() {
  const rows = new Map();
  const get = (row, path) => path.split('.').reduce((value, key) => value?.[key], row);
  const matches = (row, query) => Object.entries(query).every(([key, want]) => {
    const have = get(row, key);
    if (want && typeof want === 'object' && !(want instanceof Date)) {
      if ('$gt' in want) return have > want.$gt;
      if ('$ne' in want) return have !== want.$ne;
      if ('$regex' in want) return new RegExp(want.$regex).test(have);
    }
    return have === want;
  });
  const apply = (row, update) => { Object.assign(row, update.$set || {}); for (const key of Object.keys(update.$unset || {})) delete row[key]; return row; };
  const find = (query) => [...rows.values()].filter((row) => matches(row, query));
  return {
    rows,
    createIndex: async () => {},
    findOne: async (query) => { const row = find(query)[0]; return row ? { ...row } : null; },
    find: (query, { projection = {} } = {}) => ({ toArray: async () => find(query).map((row) => {
      const copy = { ...row };
      for (const [key, keep] of Object.entries(projection)) if (keep === 0) delete copy[key];
      return copy;
    }) }),
    insertOne: async (row) => { if (rows.has(row._id)) throw Object.assign(new Error('dup'), { code: 11000 }); rows.set(row._id, { ...row }); },
    updateOne: async (query, update, options = {}) => {
      let row = find(query)[0];
      if (!row && options.upsert) { row = { _id: query._id }; rows.set(row._id, row); }
      if (row) apply(row, update);
    },
    findOneAndUpdate: async (query, update) => { const row = find(query)[0]; return row ? { ...apply(row, update) } : null; },
    deleteOne: async (query) => { const row = find(query)[0]; if (row) rows.delete(row._id); return { deletedCount: row ? 1 : 0 }; },
  };
}
function world() {
  const tables = {};
  const db = { collection: (name) => (tables[name] ||= collection()) };
  const users = { 'Bearer jeffrey': { sub: 'auth0|admin' }, 'Bearer guest': { sub: 'auth0|guest' } };
  const shared = { authorize: async (headers) => users[headers.Authorization], hasAdmin: async (user) => user.sub === 'auth0|admin', open: async () => ({ db, disconnect: async () => {} }) };
  const devices = devicesHandler(shared);
  const call = async (handler, method, { token, body, query } = {}) => {
    const result = await handler({ httpMethod: method, headers: token ? { Authorization: 'Bearer ' + token } : {}, queryStringParameters: query, body: body && JSON.stringify(body) });
    return { status: result.statusCode, ...JSON.parse(result.body) };
  };
  return { tables, shared, devices, call };
}

// ── a software authenticator: ES256, user verified ──
function authenticator() {
  const { publicKey, privateKey } = generateKeyPairSync('ec', { namedCurve: 'P-256' });
  const id = randomBytes(20);
  let counter = 0;
  const client = (type, challenge, origin) => Buffer.from(JSON.stringify({ type, challenge, origin, crossOrigin: false }));
  const head = (flags) => { const data = Buffer.alloc(37); sha256(Buffer.from(RP_ID)).copy(data); data[32] = flags; data.writeUInt32BE(++counter, 33); return data; };
  return {
    id: b64u(id),
    register(challenge, { origin = 'https://aesthetic.computer' } = {}) {
      const length = Buffer.alloc(2); length.writeUInt16BE(id.length);
      const authData = Buffer.concat([head(0x45), Buffer.alloc(16), length, id, Buffer.from('a0', 'hex')]);
      return { id: b64u(id), clientDataJSON: b64u(client('webauthn.create', challenge, origin)), authenticatorData: b64u(authData), publicKey: b64u(publicKey.export({ format: 'der', type: 'spki' })), algorithm: -7 };
    },
    assert(challenge, { origin = 'https://aesthetic.computer', flags = 0x05 } = {}) {
      const clientDataJSON = client('webauthn.get', challenge, origin), authData = head(flags);
      const signature = createSign('sha256').update(Buffer.concat([authData, sha256(clientDataJSON)])).sign(privateKey);
      return { id: b64u(id), clientDataJSON: b64u(clientDataJSON), authenticatorData: b64u(authData), signature: b64u(signature) };
    },
  };
}
const machine = async (t, label) => {
  const home = await mkdtemp(join(tmpdir(), 'aesel-device-'));
  t.after(() => rm(home, { recursive: true, force: true }));
  return ensureDevice({ home, label });
};

test('an envelope verifies once, for its purpose, from an enrolled device, near now', async (t) => {
  const device = await machine(t, 'choowee');
  const record = { _id: device.id, owner: 'auth0|admin', state: 'enrolled', publicKey: device.publicKey };
  const used = new Set(), seen = async (key) => !used.has(key) && !!used.add(key);
  const body = envelope('aesel-self-release', { action: 'release', commit: 'c' }, { device });
  assert.deepEqual(await verifyEnvelope({ body, purpose: 'aesel-self-release', sub: 'auth0|admin', record, seen }), { action: 'release', commit: 'c' });
  await assert.rejects(verifyEnvelope({ body, purpose: 'aesel-self-release', sub: 'auth0|admin', record, seen }), /already used/);
  const fresh = () => envelope('aesel-self-release', { action: 'release' }, { device });
  await assert.rejects(verifyEnvelope({ body: fresh(), purpose: 'aesel-devices', sub: 'auth0|admin', record, seen }), /does not verify/);
  await assert.rejects(verifyEnvelope({ body: fresh(), purpose: 'aesel-self-release', sub: 'auth0|guest', record, seen }), /not enrolled/);
  await assert.rejects(verifyEnvelope({ body: fresh(), purpose: 'aesel-self-release', sub: 'auth0|admin', record: { ...record, state: 'revoked' }, seen }), /not enrolled/);
  await assert.rejects(verifyEnvelope({ body: fresh(), purpose: 'aesel-self-release', sub: 'auth0|admin', record, seen, now: Date.now() + 600_000 }), /out of date/);
  const forged = fresh(); forged.payload = JSON.stringify({ action: 'release', commit: 'evil' });
  await assert.rejects(verifyEnvelope({ body: forged, purpose: 'aesel-self-release', sub: 'auth0|admin', record, seen }), /does not verify/);
});

test('lith enrolls the first machine; it mints a passkey ticket; the passkey approves the next machine', async (t) => {
  const { tables, devices, call } = world();
  const first = await machine(t, 'neo'), second = await machine(t, 'ac0');

  assert.equal((await call(devices, 'POST', { token: 'guest', body: { action: 'request', publicKey: first.publicKey } })).status, 403);
  assert.equal((await call(devices, 'POST', { body: { action: 'request', publicKey: first.publicKey } })).status, 401);
  const asked = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: first.publicKey, label: first.label } });
  assert.equal(asked.status, 201); assert.match(asked.url, /key\.html#approve=/);
  // A waiting machine can sign nothing yet.
  const early = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'ticket', ...envelope('aesel-devices', { action: 'ticket' }, { device: first }) } });
  assert.equal(early.status, 403);
  // What `ac-deploy device CODE` does on lith.
  Object.assign(tables['aesel-devices'].rows.get(first.id), { state: 'enrolled', approvedBy: 'lith' });
  assert.equal((await call(devices, 'POST', { token: 'jeffrey', body: { action: 'status', id: first.id } })).state, 'enrolled');

  const ticket = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'ticket', ...envelope('aesel-devices', { action: 'ticket' }, { device: first }) } });
  assert.equal(ticket.status, 201);
  const code = ticket.url.split('#passkey=')[1];
  const key = authenticator();
  const options = await call(devices, 'GET', { query: { ticket: code } });
  assert.equal(options.rpId, 'aesthetic.computer');
  assert.equal((await call(devices, 'POST', { body: { action: 'register', ticket: code, credential: key.register(options.challenge, { origin: 'https://evil.example' }) } })).status, 403);
  assert.equal((await call(devices, 'POST', { body: { action: 'register', ticket: code, credential: key.register(options.challenge), label: 'phone' } })).status, 201);
  assert.equal((await call(devices, 'POST', { body: { action: 'register', ticket: code, credential: authenticator().register(options.challenge) } })).status, 404, 'a ticket registers one passkey');

  const next = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: second.publicKey, label: second.label } });
  const page = await call(devices, 'GET', { query: { code: next.code } });
  assert.deepEqual(page.passkeys, [key.id]); assert.equal(page.label, 'ac0');
  const stranger = authenticator();
  assert.equal((await call(devices, 'POST', { body: { action: 'approve', code: next.code, assertion: stranger.assert(page.challenge) } })).status, 403);
  assert.equal((await call(devices, 'POST', { body: { action: 'approve', code: next.code, assertion: key.assert('another-challenge') } })).status, 403);
  assert.equal((await call(devices, 'POST', { body: { action: 'approve', code: next.code, assertion: key.assert(page.challenge, { flags: 0x01 }) } })).status, 403, 'a touch without verification is refused');
  const approved = await call(devices, 'POST', { body: { action: 'approve', code: next.code, assertion: key.assert(page.challenge) } });
  assert.deepEqual([approved.status, approved.enrolled], [200, 'ac0']);
  assert.equal((await call(devices, 'POST', { body: { action: 'approve', code: next.code, assertion: key.assert(page.challenge) } })).status, 404, 'a code is spent once');

  const listed = await call(devices, 'GET', { token: 'jeffrey' });
  assert.deepEqual(listed.devices.map((device) => device.label).sort(), ['ac0', 'neo']);
  assert.ok(listed.devices.every((device) => !device.publicKey));
  assert.equal((await call(devices, 'POST', { token: 'jeffrey', body: { action: 'revoke', id: second.id.slice(0, 12) } })).status, 200);
  assert.equal((await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: second.publicKey } })).status, 403, 'a revoked key cannot ask again');
});

test('an enrolled machine approves another', async (t) => {
  const { tables, devices, call } = world();
  const first = await machine(t, 'neo'), second = await machine(t, 'choowee');
  await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: first.publicKey } });
  Object.assign(tables['aesel-devices'].rows.get(first.id), { state: 'enrolled' });
  const asked = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: second.publicKey, label: 'choowee' } });
  const self = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'approve-by-device', ...envelope('aesel-devices', { action: 'approve', code: asked.code }, { device: second }) } });
  assert.equal(self.status, 403, 'a waiting machine cannot approve itself');
  const done = await call(devices, 'POST', { token: 'jeffrey', body: { action: 'approve-by-device', ...envelope('aesel-devices', { action: 'approve', code: asked.code }, { device: first }) } });
  assert.deepEqual([done.status, done.enrolled], [200, 'choowee']);
});

test('only Aesel text sources in the packed folders may be sent', () => {
  for (const path of ['aesel/src/tui.mjs', 'aesel/src/terminal-sound.py', 'aesel/bin/aesel', 'aesel/shell/aesel.fish', 'aesel/src/ac/x.mjs']) assert.equal(selfPath(path), true, path);
  for (const path of ['aesel/package.json', 'aesel/src/.tui-built.mjs', 'aesel/src/../../lith/webhook.sh', 'lith/webhook.sh', 'aesel/test/x.test.mjs', 'aesel/src/x.exe', 'aesel/src//x.mjs', 'system/public/aesel.json', 'aesel/bin/sub/tool', 'aesel/src/x.mjs\n']) assert.equal(selfPath(path), false, path);
});

test('an install releases its edits onto main, and nothing else', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'aesel-self-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const knot = join(dir, 'knot.git'), work = join(dir, 'work'), mirror = join(dir, 'mirror');
  const git = (cwd, ...args) => execFileSync('git', ['-C', cwd, '-c', 'core.hooksPath=/dev/null', '-c', 'user.name=t', '-c', 'user.email=t@example.com', ...args], { encoding: 'utf8', stdio: 'pipe' }).trim();
  execFileSync('git', ['init', '-q', '--bare', '-b', 'main', knot]);
  execFileSync('git', ['init', '-q', '-b', 'main', work]);
  await mkdir(join(work, 'aesel/src'), { recursive: true });
  await mkdir(join(work, 'aesel/bin'), { recursive: true });
  await writeFile(join(work, 'aesel/package.json'), '{\n  "name": "aesel",\n  "version": "0.8.115"\n}\n');
  await writeFile(join(work, 'aesel/src/tui.mjs'), 'export const a = 1;\n');
  await writeFile(join(work, 'aesel/src/sound.py'), 'x = 1\n');
  await writeFile(join(work, 'aesel/src/other.mjs'), 'export const o = 1;\n');
  await writeFile(join(work, 'aesel/bin/aesel'), '#!/bin/sh\n');
  git(work, 'add', '.'); git(work, 'commit', '-qm', 'release'); git(work, 'push', '-q', knot, 'main');
  const installed = git(work, 'rev-parse', 'HEAD');
  // Main moves on after the install was packed, in a file the install will not touch.
  await writeFile(join(work, 'aesel/src/other.mjs'), 'export const o = 2;\n');
  git(work, 'commit', '-qam', 'later'); git(work, 'push', '-q', knot, 'main');
  execFileSync('git', ['clone', '-q', '--bare', knot, mirror]);
  git(mirror, 'remote', 'add', 'knot', knot);

  // The install: the release as unpacked, then edited in place, one file with Windows line ends.
  const install = join(dir, 'install');
  await mkdir(join(install, 'src'), { recursive: true });
  await writeFile(join(install, 'src/tui.mjs'), 'export const a = 2;\r\n');
  await writeFile(join(install, 'src/sound.py'), 'x = 1\r\n');            // only line ends differ: not an edit
  await writeFile(join(install, 'src/other.mjs'), 'export const o = 1;\n'); // untouched
  await writeFile(join(install, 'src/erase.mjs'), 'export const e = 1;\n'); // new
  await writeFile(join(install, 'src/.tui-built.mjs'), 'generated');

  const release = createRelease({ mirror, remote: 'knot', env: process.env });
  const base = await release.base(installed);
  assert.deepEqual(Object.keys(base.files).sort(), ['aesel/bin/aesel', 'aesel/src/other.mjs', 'aesel/src/sound.py', 'aesel/src/tui.mjs']);
  const files = changedFiles(install, base.files);
  assert.deepEqual(files.map((file) => [file.path, !!file.before, file.source]), [['aesel/src/erase.mjs', false, 'export const e = 1;\n'], ['aesel/src/tui.mjs', true, 'export const a = 2;\n']]);

  const device = { _id: 'd'.repeat(64), label: 'choowee' };
  await assert.rejects(release.publish({ base: installed, title: 'x', files: [{ path: 'lith/webhook.sh', before: null, source: 'rm -rf /\n' }] }, device), /Aesel source files/);
  await assert.rejects(release.publish({ base: installed, title: 'x', files: [{ ...files[1], source: 'export const = ;\n' }] }, device), /syntax/);
  await assert.rejects(release.publish({ base: installed, title: 'x', files: [{ path: 'aesel/src/other.mjs', before: base.files['aesel/src/other.mjs'], source: 'export const o = 3;\n' }] }, device), /changed on main/);
  await assert.rejects(release.publish({ base: installed, title: 'x', files: [{ ...files[1], before: 'f'.repeat(40) }] }, device), /does not match this install/);
  await assert.rejects(release.publish({ base: 'e'.repeat(40), title: 'x', files }, device), /not packed from main/);
  assert.equal(git(knot, 'rev-parse', 'main'), git(work, 'rev-parse', 'HEAD'), 'refusals commit nothing');

  const pushed = await release.publish({ base: installed, title: 'typing sounds on Windows', files }, device);
  assert.equal(pushed.version, '0.8.116');
  assert.equal(git(knot, 'rev-parse', 'main'), pushed.commit);
  assert.equal(git(knot, 'show', 'main:aesel/src/tui.mjs'), 'export const a = 2;');
  assert.equal(git(knot, 'show', 'main:aesel/src/other.mjs'), 'export const o = 2;', 'main keeps what it had');
  assert.equal(JSON.parse(git(knot, 'show', 'main:aesel/package.json')).version, '0.8.116');
  assert.deepEqual(git(knot, 'diff-tree', '--no-commit-id', '--name-only', '-r', 'main').split('\n').sort(), ['aesel/package.json', 'aesel/src/erase.mjs', 'aesel/src/tui.mjs']);
  const message = git(knot, 'show', '-s', '--format=%B', 'main');
  assert.match(message, /^Release Aesel 0\.8\.116: typing sounds on Windows\n/); assert.ok(message.trim().endsWith(TRAILER)); assert.match(message, /"choowee"/);

  assert.equal(await release.releasable(pushed.commit), '0.8.116');
  await assert.rejects(release.releasable(installed), /this service committed/);
  await assert.rejects(release.publish({ base: installed, title: 'again', files }, device), /already has these edits/);

  // The endpoint: signed in is not enough, the envelope must come from an enrolled machine.
  const { tables, shared, devices, call } = world();
  const packed = [];
  const endpoint = releaseHandler({ ...shared, release, packer: async (commit) => packed.push(commit), purger: async () => true });
  const laptop = await machine(t, 'choowee');
  assert.equal((await call(endpoint, 'POST', { token: 'guest', body: { action: 'base', commit: installed } })).status, 403);
  assert.equal((await call(endpoint, 'POST', { token: 'jeffrey', body: { action: 'base', commit: installed } })).status, 200);
  assert.equal((await call(endpoint, 'POST', { token: 'jeffrey', body: { action: 'release', commit: pushed.commit } })).status, 401, 'a bare token releases nothing');
  const signed = (payload) => call(endpoint, 'POST', { token: 'jeffrey', body: envelope('aesel-self-release', payload, { device: laptop }) });
  assert.equal((await signed({ action: 'release', commit: pushed.commit })).status, 403, 'nor does a machine that was never enrolled');
  await call(devices, 'POST', { token: 'jeffrey', body: { action: 'request', publicKey: laptop.publicKey, label: 'choowee' } });
  Object.assign(tables['aesel-devices'].rows.get(laptop.id), { state: 'enrolled' });
  const done = await signed({ action: 'release', commit: pushed.commit });
  assert.deepEqual([done.status, done.version, done.purged, packed], [200, '0.8.116', true, [pushed.commit]]);
  const replay = envelope('aesel-self-release', { action: 'release', commit: pushed.commit }, { device: laptop });
  assert.equal((await call(endpoint, 'POST', { token: 'jeffrey', body: replay })).status, 200);
  assert.equal((await call(endpoint, 'POST', { token: 'jeffrey', body: replay })).status, 409, 'a captured request cannot be sent twice');
  assert.equal((await signed({ action: 'release', commit: installed })).status, 403);
  assert.equal(await readFile(join(install, 'src/tui.mjs'), 'utf8'), 'export const a = 2;\r\n', 'the install is read, never written');
});
