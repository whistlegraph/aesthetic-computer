import { execFile } from 'node:child_process';
import { sign } from 'node:crypto';
import { lstat, readFile } from 'node:fs/promises';
import { homedir } from 'node:os';
import { promisify } from 'node:util';

// Both proofs stay scoped to a single challenge. Only Jasellite reads the key.
export async function signChallenge(nonce, domain = 'tiktok') {
  if (typeof nonce !== 'string' || !/^[a-f0-9]{48}$/.test(nonce) ||
      !['tiktok', 'tv-control', 'studio-chat'].includes(domain)) throw Error('Invalid camera challenge');
  if (process.env.RAX_TV_ON_RELAY === '1') {
    const path = homedir() + '/.config/rax-live/eye.pem';
    const info = await lstat(path);
    if (!info.isFile() || info.mode & 0o077) throw Error('Camera key not private');
    return sign(null, Buffer.from('rax:' + domain + ':' + nonce), await readFile(path)).toString('base64');
  }
  const script = 'const key=require("fs").readFileSync(require("os").homedir()+"/.config/rax-live/eye.pem");' +
    'process.stdout.write(require("crypto").sign(null,Buffer.from("rax:' + domain + ':' + nonce + '"),key).toString("base64"))';
  const { stdout } = await promisify(execFile)('ssh', [
    '-T', '-oBatchMode=yes', 'jasellite', "node -e '" + script + "'",
  ], { encoding: 'utf8', timeout: 12000 });
  if (!/^[a-zA-Z0-9+/]{86}==$/.test(stdout)) throw Error('Camera signature unavailable');
  return stdout;
}
