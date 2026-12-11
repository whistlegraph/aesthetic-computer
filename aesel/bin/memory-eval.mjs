#!/usr/bin/env node
// memory-eval.mjs — how often person memory finds what was said.
//
//   node bin/memory-eval.mjs <probes.json> [--handle jeffrey] [--transcripts DIR] [--user-only] [--misses]
//
// Builds a throwaway store in a temporary folder from the Aesel transcripts on
// this machine, never the real store, asks every probe, and prints hit@1/5/10
// with recall latency. A probe is {"q": "a paraphrased question", "a": "regex"};
// it is a hit at k when one of the top k memories matches the regex.
// Probes quote private transcripts, so the file lives outside the repository.
import {mkdtempSync,readFileSync,rmSync,readdirSync,mkdirSync,writeFileSync,cpSync} from 'node:fs';
import {tmpdir,homedir} from 'node:os';
import {join} from 'node:path';
import {openPersonMemory} from '../src/person-memory.mjs';

const args=process.argv.slice(2);
const flag=(name,fallback='')=>{const i=args.indexOf(name);return i<0?fallback:args[i+1];};
const probesPath=args.find(a=>!a.startsWith('--')&&args[args.indexOf(a)-1]!=='--handle'&&args[args.indexOf(a)-1]!=='--transcripts');
if(!probesPath){console.error('usage: memory-eval.mjs <probes.json> [--handle H] [--transcripts DIR] [--user-only] [--misses]');process.exit(2);}
const handle=flag('--handle','jeffrey');
let transcripts=flag('--transcripts',join(homedir(),'.local','share','aesel','transcripts'));
const probes=JSON.parse(readFileSync(probesPath,'utf8'));
const home=mkdtempSync(join(tmpdir(),'aesel-memory-eval-'));
try{
  if(args.includes('--user-only')){
    // A copy of the transcripts with the assistant's lines left out.
    const copy=join(home,'user-only');
    for(const name of readdirSync(transcripts)){
      try{
        const events=readFileSync(join(transcripts,name,'events.jsonl'),'utf8').split('\n').filter(l=>!l.includes('"kind":"assistant"')).join('\n');
        mkdirSync(join(copy,name),{recursive:true});
        cpSync(join(transcripts,name,'meta.json'),join(copy,name,'meta.json'));
        writeFileSync(join(copy,name,'events.jsonl'),events);
      }catch{}
    }
    transcripts=copy;
  }
  const memory=openPersonMemory({home,owner:handle});
  if(memory.error)throw new Error(memory.error);
  const started=performance.now();
  const filled=memory.backfill({transcriptsDir:transcripts});
  const fillMs=performance.now()-started;
  const stats=memory.stats();
  const reopened=performance.now();
  const again=openPersonMemory({home,owner:handle});
  const openMs=performance.now()-reopened;
  const hits={1:0,5:0,10:0},misses=[],times=[];
  for(const probe of probes){
    const answer=new RegExp(probe.a,'i');
    let results;
    for(let i=0;i<20;i++){const t=performance.now();results=again.recall(probe.q,{limit:10});times.push(performance.now()-t);}
    const rank=results.findIndex(r=>answer.test(r.text));
    for(const k of [1,5,10])if(rank>=0&&rank<k)hits[k]++;
    if(rank!==0)misses.push({q:probe.q,rank:rank<0?'-':rank+1,top:results[0]?.text.slice(0,90)||''});
  }
  times.sort((a,b)=>a-b);
  const at=(p)=>times[Math.min(times.length-1,Math.floor(times.length*p))];
  console.log(JSON.stringify({
    corpus:{turns:stats.turns,sessions:stats.sessions,added:filled.added,bytes:stats.bytes,userOnly:args.includes('--user-only')},
    probes:probes.length,hit1:hits[1],hit5:hits[5],hit10:hits[10],
    recall_ms:{p50:+at(0.5).toFixed(3),p95:+at(0.95).toFixed(3)},backfill_ms:+fillMs.toFixed(1),open_ms:+openMs.toFixed(1),
  },null,2));
  if(args.includes('--misses'))for(const miss of misses)console.log(`rank ${miss.rank}: ${miss.q}\n   top: ${miss.top}`);
}finally{rmSync(home,{recursive:true,force:true});}
