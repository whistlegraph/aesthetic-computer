#!/usr/bin/env node
// Keeper controls for the single live Origin bowl.
import { freshSession } from '../../shared/ac-token.mjs';
import { FOCUSED_BOWL, HOLIDAY_BOWL, ICE_BOWL, TIMES_BOWL } from '../world.mjs';

const [command='status', file, ...extra] = process.argv.slice(2);
const history = command === 'history', clear = command === 'clear-paint';
const holiday = command === HOLIDAY_BOWL, hours = holiday ? Number(file ?? 48) : undefined;
if (extra.length || (file && !(history && /\.(html|mp4)$/.test(file)) && !(holiday && hours > 0)) ||
    !['status','open',FOCUSED_BOWL,HOLIDAY_BOWL,ICE_BOWL,TIMES_BOWL,'clear-paint','history'].includes(command)) {
  console.error('Usage: node rax/bin/bowl.mjs status|times|ice|focused-bowl|open|holiday [hours]|clear-paint|history [film.html|film.mp4]');
  process.exit(1);
}
try {
  const base = new URL((process.env.RAX_URL || 'https://aesthetic.computer/rax').replace(/\/$/, '')+'/raxbowl/');
  const headers = {};
  if (command !== 'status') {
    const trusted = ['https://aesthetic.computer','https://rax.ac'].includes(base.origin);
    if (!trusted && !process.env.AC_TOKEN) throw Error('Set AC_TOKEN explicitly for a custom RAX_URL');
    const token = process.env.AC_TOKEN || (await freshSession()).access_token;
    if (!token) throw Error('Sign in with ac-login');
    headers.authorization = 'Bearer '+token;
  }
  async function get(path, post, binary=false) {
    const options = {headers,redirect:'error',signal:AbortSignal.timeout(20000)};
    if (post) {
      headers['content-type'] = 'application/json';
      Object.assign(options,{method:'POST',body:JSON.stringify(post)});
    }
    const r = await fetch(new URL(path,base),options);
    if (r.ok && binary) return Buffer.from(await r.arrayBuffer());
    const result = await r.json().catch(()=>null);
    if (!r.ok || !result) throw Error(result?.error || 'Bowl unavailable (HTTP '+r.status+')');
    return result;
  }
  if (history) {
    const {frames} = await get('history');
    if (!frames.every(name=>/^\d{13}-(sample|before|clear|import)\.webp$/.test(name))) throw Error('Invalid frame list');
    if (file) {
      if (!frames.length) throw Error('No paint frames yet');
      const {exportFilm} = await import('./bowl-film.mjs');
      await exportFilm(file,frames,name=>get('history/'+name,null,true));
      console.log(frames.length,'frames in',file);
    } else {
      for (const name of frames) console.log(new Date(+name.slice(0,13)).toISOString(),name.slice(14,-5));
      console.log(frames.length,'frames');
    }
  } else if (clear) {
    const result = await get('clear-paint',{action:command});
    console.log(result.room, result.mode, '· cleared',result.cleared,'tiles ·',result.remaining,'remaining');
  } else {
    const result = await get('mode',command === 'status' ? null : {mode:command,...(holiday && {hours})});
    console.log(result.room,result.mode,...(result.until ? ['until',new Date(result.until).toLocaleString()] : []));
  }
} catch (e) {
  console.error(e.code === 'ENOENT' && !history ? 'Sign in with ac-login' : e.message);
  process.exitCode = 1;
}
