// Aesel releases itself from an install, with no checkout on the machine.
//
// An installed Aesel knows the commit it was packed from (install.json). When
// it has edited its own files it sends just those here, each with the blob it
// started from, and this commits them onto the knot's main, bumps the version
// and packs the release on lith: the same steps as `ac-deploy aesel`, begun
// from the machine the change was made on.
//
// A release reaches every install, so being signed in as the maintainer is
// not enough: the request must travel in an envelope signed by a device key
// enrolled through aesel-devices.mjs. A copied token alone releases nothing.
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createHash } from 'node:crypto';
import { authorize, hasAdmin } from '../../backend/authorization.mjs';
import { connect } from '../../backend/database.mjs';
import { respond } from '../../backend/http.mjs';
import { refuse } from '../../backend/aesel-device.mjs';
import { collections, signedPayload } from './aesel-devices.mjs';

const run = promisify(execFile);
const oid = /^[a-f0-9]{40}$/;
const reply = (status, value) => respond(status, value, { 'Cache-Control': 'no-store' });
export const TRAILER = 'Aesel-Publisher: enrolled-device';
const ROOTS = ['aesel/src', 'aesel/shell', 'aesel/bin', 'aesel/layouts', 'aesel/workshop'];
const VERSION = 'aesel/package.json';

// What an install may change about itself: text sources in the folders the
// tarball carries. No dotfiles (the built bundle is one), no path tricks.
export function selfPath(path) {
  if (typeof path !== 'string' || path.length > 200 || !ROOTS.some((root) => path.startsWith(root + '/'))) return false;
  const parts = path.split('/');
  if (parts.some((part) => !/^[\w][\w.-]*$/.test(part))) return false;
  return /\.(?:mjs|js|py|txt|md|json|sh|fish|ps1|css|html)$/.test(path) || (parts[1] === 'bin' && parts.length === 3 && /^[\w-]+$/.test(parts[2]));
}
const blobId = (bytes) => createHash('sha1').update('blob ' + bytes.length + '\0').update(bytes).digest('hex');

export function validate({ base, title, files }) {
  if (!oid.test(base || '')) throw refuse(400, 'Expected the commit this install was packed from.');
  if (typeof title !== 'string' || !title.trim() || title.length > 120 || /[\r\n\x00-\x1f]/.test(title)) throw refuse(400, 'Expected a one-line description of the change.');
  if (!Array.isArray(files) || !files.length || files.length > 24) throw refuse(400, 'Expected 1–24 edited Aesel files.');
  const paths = new Set();
  for (const file of files) {
    if (!selfPath(file?.path) || paths.has(file.path) || !(file.before === null || oid.test(file.before || '')) || typeof file.source !== 'string' ||
        Buffer.byteLength(file.source) > 1024 * 1024 || file.source.includes('\0') || file.source.includes('\r')) throw refuse(400, 'Expected unique Aesel source files.');
    paths.add(file.path);
  }
}

export function createRelease({ mirror = '/opt/ac-mirror/core', remote = 'knot', env = { ...process.env, GIT_SSH_COMMAND: 'ssh -o BatchMode=yes -o StrictHostKeyChecking=yes -o IdentitiesOnly=yes -i /root/.ssh/knot_push' }, python = 'python3' } = {}) {
  const git = async (args, gitEnv = env) => (await run('git', ['-C', mirror, ...args], { env: gitEnv, timeout: 35000, maxBuffer: 8 << 20 })).stdout.trim();
  const main = async () => {
    await git(['fetch', '--quiet', remote, `refs/heads/main:refs/remotes/${remote}/main`]);
    return git(['rev-parse', `refs/remotes/${remote}/main`]);
  };
  const within = async (commit, head) => {
    if ((await git(['cat-file', '-t', commit]).catch(() => '')) !== 'commit') return false;
    return git(['merge-base', '--is-ancestor', commit, head]).then(() => true, () => false);
  };

  // Every file an install could have edited, as it was at the install's commit.
  async function base(commit) {
    if (!oid.test(commit || '')) throw refuse(400, 'Expected the commit this install was packed from.');
    if (!(await within(commit, await main()))) throw refuse(404, 'This install was not packed from main.');
    const files = {};
    for (const line of (await git(['ls-tree', '-r', commit, '--', ...ROOTS])).split('\n')) {
      const match = /^100(?:644|755) blob ([a-f0-9]{40})\t(.+)$/.exec(line);
      if (match && selfPath(match[2])) files[match[2]] = match[1];
    }
    return { commit, files };
  }

  async function check(path, file) {
    if (/\.(?:mjs|js)$/.test(path)) await run(process.execPath, ['--check', file], { timeout: 8000 }).catch(() => { throw refuse(422, `${path} failed JavaScript syntax validation.`); });
    else if (path.endsWith('.py')) await run(python, ['-I', '-B', '-c', 'import ast,sys;ast.parse(open(sys.argv[1],encoding="utf8").read())', file], { timeout: 8000 }).catch(() => { throw refuse(422, `${path} failed Python syntax validation.`); });
  }

  async function publish({ base: from, title, files }, device) {
    validate({ base: from, title, files });
    const head = await main();
    if (!(await within(from, head))) throw refuse(404, 'This install was not packed from main.');
    const dir = await mkdtemp(join(tmpdir(), 'aesel-self-'));
    const gitEnv = { ...env, GIT_INDEX_FILE: join(dir, 'index'), GIT_AUTHOR_NAME: '@jeffrey', GIT_COMMITTER_NAME: 'Aesel release',
      GIT_AUTHOR_EMAIL: 'mail@aesthetic.computer', GIT_COMMITTER_EMAIL: 'mail@aesthetic.computer' };
    try {
      await git(['read-tree', head], gitEnv);
      let changed = false;
      for (const [i, file] of files.entries()) {
        const [started, current] = await Promise.all([from, head].map(async (rev) => /^(100644|100755) blob ([a-f0-9]{40})\t/.exec(await git(['ls-tree', rev, '--', file.path]))));
        // `before` is what the install says it started from; it must be what main had at that commit…
        if ((started?.[2] || null) !== file.before) throw refuse(409, `${file.path} does not match this install's release.`);
        const bytes = Buffer.from(file.source), want = blobId(bytes);
        if (current?.[2] === want) continue;
        // …and main must not have changed the file since. Nothing is merged here.
        if ((current?.[2] || null) !== file.before) throw refuse(409, `${file.path} changed on main since this install. Update Aesel, redo the edit, and retry.`);
        const temp = join(dir, 'source-' + i + (/\.\w+$/.exec(file.path)?.[0] || ''));
        await writeFile(temp, bytes);
        await check(file.path, temp);
        const blob = await git(['hash-object', '-w', temp], gitEnv);
        await git(['update-index', '--add', '--cacheinfo', `${current?.[1] || '100644'},${blob},${file.path}`], gitEnv);
        changed = true;
      }
      if (!changed) throw refuse(409, 'Main already has these edits.');
      const manifest = await git(['show', `${head}:${VERSION}`]);
      const found = /"version":\s*"(\d+)\.(\d+)\.(\d+)"/.exec(manifest);
      if (!found) throw refuse(503, 'Could not read the Aesel version on main.');
      const version = `${found[1]}.${found[2]}.${Number(found[3]) + 1}`;
      const bumped = join(dir, 'package.json');
      await writeFile(bumped, manifest.slice(0, found.index) + `"version": "${version}"` + manifest.slice(found.index + found[0].length) + '\n');
      await git(['update-index', '--cacheinfo', `100644,${await git(['hash-object', '-w', bumped], gitEnv)},${VERSION}`], gitEnv);
      const tree = await git(['write-tree'], gitEnv);
      const commit = await git(['commit-tree', tree, '-p', head, '-m', `Release Aesel ${version}: ${title.trim()}`,
        '-m', `Sent by Aesel from an install of ${from.slice(0, 10)} on "${device.label}" (device ${device._id.slice(0, 12)}): ${files.map((file) => file.path.slice(6)).join(', ')}.`, '-m', TRAILER], gitEnv);
      await git(['push', remote, commit + ':refs/heads/main'], gitEnv).catch(() => { throw refuse(409, 'Main moved while this was being committed. Retry.'); });
      return { commit, version };
    } finally { await rm(dir, { recursive: true, force: true }); }
  }

  // Only a commit this endpoint made, and only while no later release sits on main.
  async function releasable(commit) {
    if (!oid.test(commit || '')) throw refuse(400, 'Expected a release commit.');
    const head = await main();
    if (!(await within(commit, head))) throw refuse(404, 'That commit is not on main.');
    if (!(await git(['show', '-s', '--format=%B', commit])).trim().endsWith(TRAILER)) throw refuse(403, 'Expected a release this service committed.');
    if (await git(['rev-list', '-1', `${commit}..${head}`, '--', VERSION])) throw refuse(409, 'A newer Aesel release is already on main.');
    return JSON.parse(await git(['show', `${commit}:${VERSION}`])).version;
  }
  return { base, publish, releasable };
}

// The edge keeps the tarball four hours; an updater reading the new manifest
// against the old tarball refuses the checksum until both are let go.
async function purge() {
  const { CLOUDFLARE_EMAIL: email, CLOUDFLARE_API_KEY: key, CLOUDFLARE_API_TOKEN: token } = process.env;
  const headers = { 'content-type': 'application/json', ...(email && key ? { 'X-Auth-Email': email, 'X-Auth-Key': key } : token ? { Authorization: `Bearer ${token}` } : {}) };
  if (!headers['X-Auth-Key'] && !headers.Authorization) return false;
  try {
    const zones = await (await fetch('https://api.cloudflare.com/client/v4/zones?name=aesthetic.computer', { headers, signal: AbortSignal.timeout(10000) })).json();
    const zone = zones.result?.[0]?.id;
    if (!zone) return false;
    const done = await fetch(`https://api.cloudflare.com/client/v4/zones/${zone}/purge_cache`, { method: 'POST', headers, signal: AbortSignal.timeout(15000),
      body: JSON.stringify({ files: ['https://aesthetic.computer/aesel.json', 'https://aesthetic.computer/aesel.tar.gz'] }) });
    return done.ok;
  } catch { return false; }
}

async function pack(commit) {
  await run('/usr/bin/flock', ['-w', '5', '/run/ac-deploy/aesel-release.lock', '/bin/bash', '/opt/ac/lith/release-aesel.sh', commit], { cwd: '/opt/ac', timeout: 170000, maxBuffer: 4 << 20 })
    .catch((error) => { throw refuse(502, 'The Aesel pack failed on lith: ' + String(error.stderr || error.stdout || error.message).trim().split('\n').slice(-3).join(' · ').slice(0, 400)); });
}

export function createHandler({ authorize: auth = authorize, hasAdmin: admin = hasAdmin, open = connect, release = createRelease(), packer = pack, purger = purge } = {}) {
  return async function handler(event) {
    let database;
    try {
      const user = await auth(event.headers || {});
      if (!user?.sub) return reply(401, { error: 'AC sign-in required.' });
      if (!(await admin(user))) return reply(403, { error: 'Requires verified @jeffrey maintainer identity.' });
      if (event.httpMethod !== 'POST') return reply(405, { error: 'POST required.' });
      if (typeof event.body !== 'string' || event.body.length > 6 * 1024 * 1024) return reply(413, { error: 'Release too large.' });
      let body; try { body = JSON.parse(event.body); } catch { return reply(400, { error: 'Invalid JSON.' }); }
      // Reading the base tree changes nothing and the repository is public.
      if (body?.action === 'base') return reply(200, await release.base(body.commit));
      database = await open();
      const { payload, device } = await signedPayload({ body, purpose: 'aesel-self-release', user, store: collections(database.db) });
      if (payload.action === 'push') return reply(200, await release.publish(payload, device));
      if (payload.action === 'release') {
        const version = await release.releasable(payload.commit);
        await packer(payload.commit);
        return reply(200, { commit: payload.commit, version, purged: await purger() });
      }
      return reply(400, { error: 'Unknown release request.' });
    } catch (error) {
      return reply(error.status || 503, { error: error.status ? error.message : 'Release service could not confirm completion. Check https://aesthetic.computer/aesel.json before retrying.' });
    } finally { await database?.disconnect?.(); }
  };
}

export const handler = createHandler();
