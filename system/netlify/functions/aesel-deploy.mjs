// A verified maintainer publishes committed public piece edits through the knot mirror.
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createHash } from 'node:crypto';
import { releasePath } from '../../../aesel/src/release-path.mjs';
import { authorize, hasAdmin } from '../../backend/authorization.mjs';
import { respond } from '../../backend/http.mjs';

const run = promisify(execFile);
const mirror = '/opt/ac-mirror/core';
const oid = /^[a-f0-9]{40}$/;
const gitEnv = { ...process.env, GIT_SSH_COMMAND:'ssh -o BatchMode=yes -o StrictHostKeyChecking=yes -o IdentitiesOnly=yes -i /root/.ssh/knot_push' };
const git = async (args, env=gitEnv) => (await run('git',['-C',mirror,...args],{env,timeout:35000,maxBuffer:4<<20})).stdout.trim();
function fail(status,message) { throw Object.assign(Error(message),{status}); }
const reply = (status,value) => respond(status,value,{'Cache-Control':'no-store'});

export function validateFiles(files) {
  if (!Array.isArray(files) || !files.length || files.length>24) fail(400,'Expected 1–24 edited piece files.');
  const paths=new Set();
  for (const f of files) {
    if (typeof f?.path !== 'string' || !releasePath(f.path) || paths.has(f.path) || typeof f.before !== 'string' || !oid.test(f.before) || typeof f.source!=='string' ||
        Buffer.byteLength(f.source)>1024*1024 || f.source.includes('\0')) fail(400,'Expected unique, existing public piece or Rax renderer source files.');
    paths.add(f.path);
  }
}
async function publish(files,message) {
  validateFiles(files);
  if (typeof message!=='string' || !message.trim() || message.length>180 || /[\r\n\x00-\x1f]/.test(message)) fail(400,'Expected a one-line commit title.');
  await git(['fetch','--quiet','knot','refs/heads/main:refs/remotes/knot/main']);
  const head=await git(['rev-parse','refs/remotes/knot/main']);
  const dir=await mkdtemp(join(tmpdir(),'aesel-release-'));
  const env={...gitEnv,GIT_INDEX_FILE:join(dir,'index'),GIT_AUTHOR_NAME:'@jeffrey',GIT_COMMITTER_NAME:'Aesel release',
    GIT_AUTHOR_EMAIL:'mail@aesthetic.computer',GIT_COMMITTER_EMAIL:'mail@aesthetic.computer'};
  try {
    await git(['read-tree',head],env);
    let changed=false;
    for (const [i,file] of files.entries()) {
      const entry=await git(['ls-tree',head,'--',file.path]);
      const match=/^100644 blob ([a-f0-9]{40})\t/.exec(entry);
      if (!match) fail(409,'Piece is missing or is not a regular source file.');
      const bytes=Buffer.from(file.source);
      const want=createHash('sha1').update('blob '+bytes.length+'\0').update(bytes).digest('hex');
      if (match[1]===want) continue;
      if (match[1]!==file.before) fail(409,'Piece changed on main. Rebase, test, and retry.');
      const tmp=join(dir,'source-'+i+'.mjs');
      await writeFile(tmp,bytes);
      await run(process.execPath,['--check',tmp],{timeout:5000}).catch(()=>fail(422,'Piece failed JavaScript syntax validation.'));
      const blob=await git(['hash-object','-w',tmp],env);
      await git(['update-index','--cacheinfo','100644',blob,file.path],env);
      changed=true;
    }
    if (!changed) return {commit:head,unchanged:true};
    // The fast deployment path may advance an already-current release by this single piece edit.
    const live=(await run('git',['-C','/opt/ac','rev-parse','HEAD'])).stdout.trim();
    if (live!==head) fail(409,'Another release is pending. Retry once production catches up.');
    const tree=await git(['write-tree'],env);
    const commit=await git(['commit-tree',tree,'-p',head,'-m',message.trim(),'-m','Aesel-Publisher: verified-maintainer'],env);
    await git(['push','knot',commit+':refs/heads/main'],env).catch(()=>fail(409,'Knot push was not confirmed. Retry from current main.'));
    return {commit};
  } finally { await rm(dir,{recursive:true,force:true}); }
}

export async function handler(event) {
  try {
    const user=await authorize(event.headers || {});
    if (!user?.sub) return reply(401,{error:'AC sign-in required.'});
    if (!await hasAdmin(user)) return reply(403,{error:'Requires verified @jeffrey maintainer identity.'});
    if (event.httpMethod==='GET') return reply(200,{capability:'deploy-public-pieces', raxRenderer:true});
    if (event.httpMethod!=='POST') return reply(405,{error:'POST required.'});
    if (typeof event.body!=='string' || event.body.length>4*1024*1024) return reply(413,{error:'Release too large.'});
    let body; try {body=JSON.parse(event.body);} catch {return reply(400,{error:'Invalid JSON.'});}
    if (body?.action==='push') return reply(200,await publish(body.files,body.message));
    if (body?.action!=='deploy' || typeof body?.commit !== 'string' || !oid.test(body.commit)) return reply(400,{error:'Invalid release request.'});
    const sha=body.commit;
    const message=await git(['show','-s','--format=%B',sha]);
    const changes=(await git(['diff-tree','--no-commit-id','--name-only','-r',sha])).split('\n');
    if (!message.endsWith('Aesel-Publisher: verified-maintainer') || !changes.every(p=>releasePath(p))) return reply(403,{error:'Expected an authorized source release.'});
    const parent=await git(['rev-parse',sha+'^']);
    const live=(await run('git',['-C','/opt/ac','rev-parse','HEAD'])).stdout.trim();
    if (live===sha) return reply(200,{commit:sha});
    if (live!==parent) return reply(409,{error:'Production moved. Verify served pieces before retrying.'});
    await run('/usr/bin/flock',['-w','5','/run/ac-deploy/aesel-pieces.lock','/opt/ac/lith/webhook.sh'],
      {cwd:'/opt/ac',env:{...process.env,DEPLOY_BRANCH:'main',EXPECTED_COMMIT:sha},timeout:145000});
    return reply(200,{commit:sha});
  } catch(error) {
    return reply(error.status||503,{error:error.status?error.message:'Release service could not confirm completion. Check production before retrying.'});
  }
}
