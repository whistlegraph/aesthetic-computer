import { execFileSync } from 'node:child_process';
import { existsSync, realpathSync } from 'node:fs';
import { homedir } from 'node:os';
import { join, parse, resolve } from 'node:path';

// Read Git metadata only. The command takes no filenames, credentials, or URLs.
// Ignore inherited Git overrides so a caller inside a hook sees the actual checkout.
function git(directory, args) {
  try {
    return execFileSync('git', ['-C', directory, ...args], {
      env: { PATH: process.env.PATH, GIT_NO_LAZY_FETCH: '1', GIT_OPTIONAL_LOCKS: '0' },
      encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'], timeout: 3000,
    }).trim();
  } catch { return ''; }
}

function checkout(directory) {
  const root = git(directory, ['rev-parse', '--show-toplevel']);
  try {
    if (!root || realpathSync(root) !== realpathSync(directory)) return 'no checkout';
  } catch { return 'no checkout'; }
  const head = git(root, ['rev-parse', '--verify', 'HEAD']);
  if (!/^[0-9a-f]{40,64}$/.test(head)) return 'no readable revision';
  const cached = git(root, ['rev-parse', '--verify', 'refs/remotes/origin/main']);
  const detail = /^[0-9a-f]{40,64}$/.test(cached)
    ? 'cached origin/main ' + cached.slice(0, 12) : 'no cached origin/main';
  return head.slice(0, 12) + ' · ' + detail;
}

function liveVaultRevision(vault, home, env) {
  // Only use the registered AC vault destination. Run the authenticated call
  // outside the checkout so its credential helpers and SSH commands cannot run.
  const configured = git(vault, ['config', '--local', '--get', 'remote.origin.url']).replace(/\.git$/, '');
  const repo = 'whistlegraph/aesthetic-computer-vault';
  const https = 'https://github.com/' + repo;
  const ssh = 'git@github.com:' + repo;
  const url = configured === https ? https :
    [ssh, 'ssh://git@github.com/' + repo].includes(configured) ? ssh : '';
  if (!url) throw Error('Live check requires the Aesthetic Computer vault GitHub origin.');
  const hostEnv = { PATH: env.PATH, HOME: home, GIT_ALLOW_PROTOCOL: url === https ? 'https' : 'ssh', GIT_TERMINAL_PROMPT: '0', GCM_INTERACTIVE: 'never',
    GIT_SSH_COMMAND: 'ssh -o BatchMode=yes -o ConnectTimeout=5' };
  for (const name of ['SSH_AUTH_SOCK', 'XDG_CONFIG_HOME', 'DBUS_SESSION_BUS_ADDRESS', 'XDG_RUNTIME_DIR']) {
    if (env[name]) hostEnv[name] = env[name];
  }
  try {
    const result = execFileSync('git', ['-c', 'http.followRedirects=false', 'ls-remote', '--exit-code', url, 'refs/heads/main'], {
      cwd: parse(home).root, env: hostEnv, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'], timeout: 12000,
    });
    const match = /^([0-9a-f]{40,64})\trefs\/heads\/main\s*$/.exec(result);
    if (match) return match[1].slice(0, 12);
  } catch {}
  throw Error('Could not read vault main using the host Git credentials.');
}

export function vaultStatus({ cwd = process.cwd(), home = homedir(), env = process.env, remote = false } = {}) {
  const workspace = git(cwd, ['rev-parse', '--show-toplevel']) || join(home, 'aesthetic-computer');
  const candidates = [
    join(workspace, 'aesthetic-computer-vault'),
    join(home, 'aesthetic-computer', 'aesthetic-computer-vault'),
    join(home, 'aesthetic-computer-vault'),
  ];
  const vault = env.AC_VAULT ? resolve(cwd, env.AC_VAULT) : candidates.find(path => existsSync(join(path, '.git')));
  const local = vault ? checkout(vault) : 'no checkout';
  const status = 'Workspace · ' + checkout(workspace) + '\nVault · ' + local;
  if (!remote) return status;
  if (local === 'no checkout') throw Error('The vault checkout is unavailable.');
  return status + '\nVault live main · ' + liveVaultRevision(vault, home, env);
}
