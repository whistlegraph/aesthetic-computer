import { readFileSync, writeFileSync, mkdirSync, renameSync } from 'node:fs';
import { join } from 'node:path';
import { dataDir } from './paths.mjs';

const api = 'https://aesthetic.computer/api/aesel-thread-id';
const valid = code => typeof code === 'string' && /^[bdfgklmnprstvz](?:[aeiou][bdfgklmnprstvz]){1,4}[aeiou]?$/.test(code);
export const validThreadId = id => typeof id === 'string' && /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/.test(id);
const directory = () => join(dataDir(),'thread-codes');
export function savedThreadCode(id) {
  if (!validThreadId(id)) return "";
  try { const code=readFileSync(join(directory(),id),'utf8'); return valid(code)?code:''; } catch { return ''; }
}
export async function claimThreadCode(session,id,name) {
  if (!validThreadId(id)) throw Error("Invalid session ID.");
  const response=await fetch(api,{method:'POST',redirect:'error',headers:{Authorization:'Bearer '+await session.token(),'Content-Type':'application/json'},
    body:JSON.stringify({sessionId:id,name}),signal:AbortSignal.timeout(12000)});
  if (!response.ok) throw Error('Thread registry returned '+response.status);
  const {code}=await response.json();
  if (!valid(code)) throw Error('Invalid thread code response');
  mkdirSync(directory(),{recursive:true,mode:0o700});
  const file=join(directory(),id), temp=file+'.'+process.pid;
  writeFileSync(temp,code,{mode:0o600});renameSync(temp,file);
  return code;
}
export async function resolveThreadCode(session,input) {
  const code=input.replace(/^&/,'');
  if (!valid(code)) throw Error('Expected an Aesel thread code such as &sol.');
  const response=await fetch(api+'?code='+encodeURIComponent(code),{redirect:'error',headers:{Authorization:'Bearer '+await session.token()},signal:AbortSignal.timeout(12000)});
  if (!response.ok) throw Error(response.status===404?'Unknown thread code.':'Thread lookup returned '+response.status);
  return (await response.json()).sessionId;
}
import { createHash } from 'node:crypto';
function providerFile(backend,thread) {
  return join(directory(),'provider-'+createHash('sha256').update(backend+'\0'+thread).digest('hex'));
}
export function resumedThreadId(backend,thread) {
  if(!thread)return '';
  try {const id=readFileSync(providerFile(backend,thread),'utf8');return /^[a-f0-9-]{36}$/.test(id)?id:'';} catch{return '';}
}
export function rememberThreadId(backend,thread,id) {
  if(!thread)return;
  try{mkdirSync(directory(),{recursive:true,mode:0o700});writeFileSync(providerFile(backend,thread),id,{mode:0o600});}catch{}
}
