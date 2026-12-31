import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { vaultStatus } from '../src/vault-status.mjs';

test('vault checks require a separate checkout and a registered live origin', t => {
  const home = mkdtempSync(join(tmpdir(), 'aesel-vault-'));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const cwd = join(home, 'aesthetic-computer');
  const vault = join(cwd, 'aesthetic-computer-vault');
  mkdirSync(vault, { recursive: true });
  const git = (dir, ...args) => execFileSync('git', ['-C', dir, ...args], { stdio: 'ignore' });
  const options = { home, cwd, env: {} };
  git(cwd, 'init', '-q');
  assert.match(vaultStatus(options), /Vault · no checkout$/);
  git(vault, 'init', '-q');
  git(vault, '-c', 'user.name=Test', '-c', 'user.email=test@example.org', '-c', 'commit.gpgSign=false',
    '-c', 'core.hooksPath=/dev/null', 'commit', '--allow-empty', '-qm', 'fixture');
  writeFileSync(join(vault, '.env'), 'TOKEN=fixture-private');
  git(vault, 'remote', 'add', 'origin', 'https://fixture-private@example.invalid/repo');
  const local = vaultStatus(options);
  assert.match(local, /Vault · [0-9a-f]{12} · no cached origin\/main$/);
  assert.ok(!local.includes(home) && !local.includes('fixture-private'));
  assert.throws(() => vaultStatus({ ...options, remote: true }), {
    message: 'Live check requires the Aesthetic Computer vault GitHub origin.',
  });
  assert.match(vaultStatus({ ...options, env: { AC_VAULT: join(home, 'absent') } }), /Vault · no checkout$/);
});
