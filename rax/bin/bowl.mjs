#!/usr/bin/env node
// Read the live mode, or change it without disconnecting the room.
import { freshSession } from '../../shared/ac-token.mjs';
import { FOCUSED_BOWL } from '../world.mjs';

const [mode, ...extra] = process.argv.slice(2);
if (extra.length || ![undefined, 'status', 'open', FOCUSED_BOWL].includes(mode)) {
  console.error('Usage: node rax/bin/bowl.mjs [status|focused-bowl|open]');
  process.exit(1);
}
try {
  const base = process.env.RAX_URL || 'https://aesthetic.computer/rax';
  const url = new URL(base.replace(/\/$/, '') + '/raxbowl/mode');
  const options = {redirect:'error', signal:AbortSignal.timeout(15000)};
  if (mode && mode !== 'status') {
    const trusted = ['https://aesthetic.computer','https://rax.ac'].includes(url.origin);
    if (!trusted && !process.env.AC_TOKEN) throw Error('Set AC_TOKEN explicitly for a custom RAX_URL');
    const token = process.env.AC_TOKEN || (await freshSession()).access_token;
    if (!token) throw Error('Sign in with ac-login');
    Object.assign(options, {method:'POST', body:JSON.stringify({mode}),
      headers:{authorization:'Bearer '+token,'content-type':'application/json'}});
  }
  const response = await fetch(url, options);
  const result = await response.json().catch(() => null);
  if (!response.ok || !result?.mode) throw Error(result?.error || 'Mode unavailable (HTTP '+response.status+')');
  console.log(result.room, result.mode);
} catch (e) {
  console.error(e.code === 'ENOENT' ? 'Sign in with ac-login' : e.message);
  process.exitCode = 1;
}
