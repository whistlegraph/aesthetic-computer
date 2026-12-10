import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdirSync, writeFileSync, renameSync } from 'node:fs';
import { join } from 'node:path';
import { dataDir } from './paths.mjs';
import { ACSession } from './ac-session.mjs';

const origin='https://aesthetic.computer';
export const releaseFile=id=>join(dataDir(),'releases',id+'.json');
export async function deployPiece(ref='HEAD',{session=new ACSession(),id=process.env.AESEL_SESSION_ID,cwd=process.cwd(),onProgress=()=>{}}={}) {
  const git=args=>execFileSync('git',args,{cwd,encoding:'utf8',maxBuffer:5<<20,stdio:['ignore','pipe','pipe']});
  function progress(stage,commit='') {
    if (/^[a-f0-9-]{36}$/.test(id||'')) {
      mkdirSync(join(dataDir(),'releases'),{recursive:true,mode:0o700});
      const file=releaseFile(id),temp=file+'.'+process.pid;
      writeFileSync(temp,JSON.stringify({stage,commit}),{mode:0o600});renameSync(temp,file);
    }
    onProgress(stage,commit);
  }
  async function request(body) {
    const res=await fetch(origin+'/api/aesel-deploy',{method:'POST',redirect:'error',headers:{Authorization:'Bearer '+await session.token(),'Content-Type':'application/json'},
      body:JSON.stringify(body),signal:AbortSignal.timeout(155000)});
    const result=await res.json();
    if (!res.ok) throw Error(result.error||'Release service returned '+res.status);
    return result;
  }
  let commit='';
  try {
    progress('check');
    const sha=git(['rev-parse','--verify','--end-of-options',ref+'^{commit}']).trim();
    const parents=git(['show','-s','--format=%P',sha]).trim().split(' ');
    if (parents.length!==1 || !parents[0]) throw Error('Choose one tested, non-merge piece commit.');
    const changed=git(['diff-tree','--no-commit-id','--no-renames','--name-only','-r','-z',sha]).split('\0').filter(Boolean);
    if (!changed.length||changed.length>24 || changed.some(p=>!/^system\/public\/aesthetic\.computer\/disks\/(?:[\w-]+\/)*[\w-]+\.mjs$/.test(p))) throw Error('Account-based release takes one commit editing existing public piece modules.');
    const files=changed.map(path=>{
      for (const rev of [parents[0],sha]) if (!git(['ls-tree',rev,'--',path]).startsWith('100644 blob ')) throw Error('Expected regular, existing piece files.');
      return {path,before:git(['rev-parse',parents[0]+':'+path]).trim(),source:git(['show',sha+':'+path])};
    });
    progress('push');
    const pushed=await request({action:'push',message:git(['show','-s','--format=%s',sha]).trim(),files});
    commit=pushed.commit;
    if (!/^[a-f0-9]{40}$/.test(commit)) throw Error('Invalid release receipt.');
    progress('deploy',commit);
    const refURL=origin+'/.commit-ref?release='+Date.now();
    if ((await (await fetch(refURL,{cache:'no-store',signal:AbortSignal.timeout(10000)})).text()).trim()!==commit)
      await request({action:'deploy',commit});
    progress('verify',commit);
    for(const file of files) {
      const url=origin+'/'+file.path.slice('system/public/aesthetic.computer/'.length)+'?release='+commit;
      const response=await fetch(url,{cache:'no-store',signal:AbortSignal.timeout(15000)});
      const hash=input=>createHash('sha256').update(input).digest('hex');
      if (!response.ok || hash(Buffer.from(await response.arrayBuffer()))!==hash(file.source)) throw Error('Served bytes differ for '+file.path);
    }
    const served=await fetch(origin+'/.commit-ref?release='+Date.now(),{cache:'no-store',signal:AbortSignal.timeout(10000)});
    if (!served.ok || (await served.text()).trim()!==commit) throw Error('Production revision changed during verification. Retry to verify the current release.');
    progress('live',commit);return commit;
  } catch(error) {progress('failed',commit);throw error;}
}
