import { execFileSync } from 'node:child_process';
import { codeFiles, gameplay, regression } from '../ask-code.mjs';

const reject = (repair,detail) => { throw Object.assign(Error('Unsupported gameplay change'),{reason:'scope',repair,detail}); };

// Read blobs together from the fetched tree. No worktree, filters, or links.
export function readGame(root,base) {
  const git = (args,input) => execFileSync('git',args,{cwd:root,input,maxBuffer:24<<20,timeout:30000});
  const names = new Map();
  for (const line of git(['ls-tree','-r',base,'rax']).toString().split('\n')) {
    const [,hash,file] = /^100644 blob ([a-f0-9]{40})\trax\/(.+)$/.exec(line) || [];
    if (gameplay.has(file) || regression(file)) names.set(file,hash);
  }
  const data = git(['cat-file','--batch'],[...names.values()].join('\n')+'\n');
  const sources = new Map();
  let offset = 0;
  for (const [file,hash] of names) {
    const start = data.indexOf(10,offset)+1;
    const [oid,type,size] = data.toString('ascii',offset,start-1).split(' ');
    if (oid !== hash || type !== 'blob' || !/^\d+$/.test(size)) reject();
    sources.set(file,data.toString('utf8',start,start+Number(size)));
    offset = start+Number(size)+1;
  }
  return sources;
}

export async function proposeGame(coder,root,base,task,reference) {
  const sources = readGame(root,base);
  const writable = [...sources.keys()].filter(f=>gameplay.has(f));
  // Give the coder one opportunity to repair an inexact hunk before
  // spending a review on it. Scope failures never become repair prompts.
  const validate = edits => {
    try { applyEdits(edits,sources); }
    catch (error) {
      if (error.repair) return error.repair;
      throw error;
    }
  };
  let edits;
  try { edits = await coder({task,reference,sources,writable,validate,onDecline:detail=>reject(undefined,detail)}); }
  catch (error) {
    if (error?.reason === 'scope') throw error;
    throw Object.assign(Error('Code proposal failed'),{reason:error?.reason === 'login' ? 'login' : 'model',detail:error?.detail});
  }
  return applyEdits(edits,sources);
}

function applyEdits(edits,sources) {
  if (!Array.isArray(edits) || edits.length > 40 || JSON.stringify(edits).length > 48000) reject();
  const changed = new Map();
  for (const edit of edits) {
    const {file,before,after} = edit ?? {};
    if (typeof before !== 'string' || typeof after !== 'string' || before === after || after.includes('\0')) reject();
    // Defense in depth alongside review and isolation. No new system
    // access, network endpoints or dynamic execution in generated code.
    const added = regression(file) ? after.replaceAll('process.env.NODE_TEST_CONTEXT','') : after;
    if (/\b(?:process|globalThis|require|eval|Function|WebSocket|XMLHttpRequest|fetch|localStorage|sessionStorage|sendBeacon|child_process|__proto__|constructor)\b|node:(?!(?:test|assert\/strict)['"])|https?:\/\//.test(added)) reject();
    if (regression(file)) {
      if (sources.has(file) || changed.has(file) || before || !after.trim()) reject();
      changed.set(file,after);
    } else {
      if (!gameplay.has(file) || !before || !sources.has(file)) reject();
      const source = changed.get(file) ?? sources.get(file);
      const at = source.indexOf(before);
      if (at < 0 || source.lastIndexOf(before) !== at)
        reject('Read '+file+' again. The before text for edit '+(edits.indexOf(edit)+1)+' is missing or ambiguous.');
      changed.set(file,source.slice(0,at)+after+source.slice(at+before.length));
    }
  }
  if (!codeFiles([...changed.keys()])) reject();
  return changed;
}
