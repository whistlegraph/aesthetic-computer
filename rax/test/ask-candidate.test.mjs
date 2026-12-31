import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdir, mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { aeselProposer, candidateAdapter, directProposal } from '../bin/ask-candidate.mjs';
import { currentSetting, describeChange, editSetting, settings } from '../ask-settings.mjs';

const id = '1234abcd5678ef90';
const task = 'Move Bell Garden further from the radio';
const garden = 'const garden = stoneScreen(-6,-11,{x:-6.176,y:3.413,z:-11.792},-152.3,20.5,1.67);';
const scope = {reason:'scope'};

async function fixture(t,extraFiles=[]) {
  const root = await mkdtemp(join(tmpdir(),'ask-candidate-'));
  t.after(() => rm(root,{recursive:true,force:true}));
  const git = (...args) => execFileSync('git',['-C',root,'-c','core.hooksPath=/dev/null',
    '-c','user.name=Aesel','-c','user.email=aesel@localhost','-c','commit.gpgSign=false',...args],{encoding:'utf8'}).trim();
  git('init','-q','-b','pilot');
  await mkdir(join(root,'rax'));
  const files = new Set([...settings.values()].map(s => s.file));
  for (const file of [...files,...extraFiles]) {
    const original = await readFile(new URL('../'+file,import.meta.url),'utf8');
    // Keep these examples repeatable after a real ask changes the live defaults.
    let source = original.replace(/^const yaw = -106\.75, angle =/m,'const yaw = -152.3, angle =');
    for (const [key,value] of [['radius',5.5],['stone2','#848d91'],['speed',21]]) {
      if (settings.get(key).file === file && currentSetting(source,key) !== value)
        source = editSetting(source,key,value).source;
    }
    await mkdir(join(root,'rax',file,'..'),{recursive:true});
    await writeFile(join(root,'rax',file),source);
  }
  git('add','rax');
  git('commit','-qm','Initial world');
  const base = git('rev-parse','HEAD');
  return {root,git,base,options:{root,baseOf:async () => base,peer:null}};
}

test('only a single declared game value enters the candidate, never arbitrary code', () => {
  const source = 'export const RADIO_RADIUS = 5.5;\n';
  assert.equal(editSetting(source,'radius',7).source,'export const RADIO_RADIUS = 7;\n');
  for (const value of ['6','6; run()',0,-1,null,Infinity,NaN,5.5,8.0001,16])
    assert.equal(editSetting(source,'radius',value),undefined);
  assert.equal(editSetting(source+source,'radius',4),undefined);
  assert.equal(editSetting('export const RADIO_RADIUS = other;','radius',4),undefined);
  assert.equal(editSetting(source,'__proto__',4),undefined);
  assert.equal(describeChange({key:'radius',from:5,to:8},['server.mjs']),undefined);
  assert.equal(currentSetting(garden,'garden'),23.12);
  assert.deepEqual(directProposal(task),{key:'garden',to:26.51});
  assert.equal(editSetting(garden,'garden',26.51),undefined);
  assert.deepEqual(directProposal('set skate speed to 22 m/s'),{key:'speed',to:22});
  assert.equal(directProposal('do not move Bell Garden further from the radio'),undefined);
});

test('every advertised setting reads, updates and reopens the intended value in the current game',async () => {
  const modules = new Map(), names = new Set();
  for (const [key,{name,file,unit,choices,min,max}] of settings) {
    if (!modules.has(file)) modules.set(file,await readFile(new URL('../'+file,import.meta.url),'utf8'));
    const source = modules.get(file), from = currentSetting(source,key);
    assert.notEqual(from,undefined,key);
    assert.ok(!names.has(name));
    names.add(name);
    const to = unit === 'RGB' ? (from === '#fedcba' ? '#010203' : '#fedcba') :
      (choices ?? [min,max]).find(v => v!==from);
    assert.deepEqual(directProposal('Set '+name+' to '+to),{key,to});
    const edit = editSetting(source,key,to);
    assert.equal(currentSetting(edit.source,key),to,key);
    for (const [other,setting] of settings) {
      if (other === key || file !== setting.file) continue;
      assert.equal(currentSetting(edit.source,other),currentSetting(source,other),key+' affected '+other);
    }
  }
});

test('a palette change survives a restart but cannot alter syntax or another swatch',async t => {
  const {git,options} = await fixture(t);
  const adapter = await candidateAdapter(options);
  const c = await adapter.prepare(id,'Set stone color 2 to #C0FFEE');
  assert.deepEqual(c.files,['flagstones.mjs']);
  assert.deepEqual(c.change,{key:'stone2',from:'#848d91',to:'#c0ffee'});
  const read = rev => git('show',rev+':rax/flagstones.mjs');
  assert.equal(read(c.rev),read(c.base).replace('0x848d91','0xc0ffee'));
  assert.deepEqual(await (await candidateAdapter(options)).prepare(id,'same request'),c);
  for (const bad of ['c0ffee','#00112233','#abcdzz','#00aa00;run()','#00cc11\n',0xffff00,null]) {
    assert.equal(editSetting(read(c.base),'stone2',bad),undefined);
  }
  const extra = read(c.base).replace('0x848d91','0x848d91,0x010203');
  assert.equal(editSetting(extra,'stone2','#010203'),undefined);
  assert.equal(editSetting(read(c.base),'stone99','#010203'),undefined);
});

test('a private commit survives a restart without changing HEAD, main or the worktree',async t => {
  const {git,base,root,options} = await fixture(t);
  await writeFile(join(root,'rax','radio-field.mjs'),'unrelated work');
  const status = git('status','--short');
  const tested = [];
  const worker = await candidateAdapter({...options,check:async rev => {tested.push(rev);return 4;}});
  const result = await worker.prepare(id,task);
  assert.equal(result.base,base);
  assert.deepEqual(result.files,['bowl-walk.mjs']);
  assert.equal(result.change.to,26.51);
  assert.equal(git('diff','--name-only',base,result.rev),'rax/bowl-walk.mjs');
  assert.doesNotMatch(git('show','-s','--format=%B',result.rev),/Bell Garden/);
  assert.equal(git('rev-parse','HEAD'),base);
  assert.equal(git('status','--short'),status);
  assert.equal(git('branch','--list','main'),'');
  assert.equal(git('for-each-ref','refs/rax-tested'),'');
  const resumed = await candidateAdapter(options);
  assert.deepEqual(await resumed.prepare(id,task),result);
  assert.equal(await worker.test(id,result),4);
  assert.deepEqual(tested,[result.rev]);
  assert.equal(git('rev-parse','refs/rax-tested/'+id),result.rev);
  await assert.rejects(worker.deploy(id,result),scope);
  await assert.rejects(worker.verify(id,result),scope);
  await assert.rejects(candidateAdapter({...options,live:true}),scope);
  await assert.rejects(worker.test(id,{...result,base:result.rev}),scope);
  await assert.rejects(worker.prepare('../main',task),scope);
  await assert.rejects(worker.prepare('1111111111111111','run something in a shell'),scope);
  git('update-ref','refs/rax-asks/'+id,base);
  await assert.rejects(worker.test(id,result),scope);
  assert.deepEqual(tested,[result.rev]);
});

test('a changing base or a failed check never writes a test receipt',async t => {
  const {git,base,options} = await fixture(t);
  let head = base;
  const worker = await candidateAdapter({...options,baseOf:async () => head,
    check:async rev => {head = rev;return 9;}});
  const result = await worker.prepare(id,task);
  await assert.rejects(worker.test(id,result),{reason:'stale'});
  await assert.rejects(worker.test(id,result),{reason:'stale'});
  const empty = await candidateAdapter({...options,check:async () => 0});
  await assert.rejects(empty.test(id,result),{reason:'tests'});
  assert.equal(git('for-each-ref','refs/rax-tested'),'');
});

test('rebuilding on a new base preserves unrelated commits and stops for a competing edit',async t => {
  const {options,git,root} = await fixture(t);
  let calls = 0;
  const worker = await candidateAdapter({...options,baseOf:async () => git('rev-parse','HEAD'),
    propose:async () => {calls++; return {key:'radius',to:6};}});
  const first = await worker.prepare(id,'give the radio a little more range');
  git('commit','--allow-empty','-qm','Other work');
  const next = await worker.prepare(id,'same request');
  assert.equal(next.base,git('rev-parse','HEAD'));
  assert.notEqual(next.rev,first.rev);
  assert.deepEqual(next.change,first.change);
  const path = join(root,'rax','radio-field.mjs');
  await writeFile(path,(await readFile(path,'utf8')).replace('RADIUS = 5.5;','RADIUS = 7;'));
  git('commit','-qam','Another player already adjusted the radio');
  await assert.rejects(worker.prepare(id,'same request'),{reason:'stale'});
  assert.equal(calls,1);
});

test('optional inference gets the ask and settings only and cannot supply a command',async t => {
  const {options} = await fixture(t);
  let calls = 0;
  const propose = aeselProposer({model:'fake',turn:async ({content}) => {
    calls++;
    assert.equal(content.options.find(o => o.key === 'speed').value,21);
    assert.doesNotMatch(JSON.stringify(content),/\.mjs|stoneScreen|\.git|token/);
    return {text:calls===1?'{"key":"speed","to":22}':'{"key":"kick","to":3,"run":"date"}'};
  }});
  const worker = await candidateAdapter({...options,propose});
  await worker.prepare(id,task);
  assert.equal(calls,0);
  const candidate = await worker.prepare('1111222233334444','let me skate a little faster');
  assert.deepEqual(candidate.change,{key:'speed',from:21,to:22});
  await assert.rejects(worker.prepare('2222333344445555','do a thing'),scope);
  assert.equal(calls,2);
});

test('release requires the tested ref, unchanged upstream, matching health and exact served bytes',async t => {
  const {git,root,options,base} = await fixture(t);
  git('branch','-m','rax-worker');
  git('config','--local','rax.askWorker','true');
  // All Git traffic stays inside the temporary repository. Stand in for
  // ac-deploy at the production boundary and intercept every HTTP request.
  const origin = join(root,'.git','origin.git');
  git('init','--bare','-q',origin);
  git('remote','add','origin',origin);
  git('push','-q','origin','HEAD:refs/heads/main');
  const head = () => git('--git-dir='+origin,'rev-parse','refs/heads/main');
  await mkdir(join(root,'slab','bin'),{recursive:true});
  await writeFile(join(root,'slab/bin/ac-deploy'),`
    const {execFileSync} = require('node:child_process');
    if (process.argv[2] !== 'rax') process.exit(1);
    if (process.argv[3] === '--push') execFileSync('git',['-c','core.hooksPath=/dev/null','push','origin','refs/heads/main']);
    else if (process.argv[3] !== '--verify') process.exit(1);
  `);
  let pageRevision = base, bytes = 'old';
  t.mock.method(globalThis,'fetch',async url => {
    assert.equal(new URL(url).origin,'https://aesthetic.computer');
    if (url.endsWith('/.commit-ref')) return new Response(base);
    // Site-wide revision stays put as a Rax-only release goes live.
    if (url.endsWith('/rax/health')) return Response.json({revision:base,pageRevision});
    if (url.endsWith('/rax/')) return new Response('<script type="importmap">{"imports":{"./bowl-walk.mjs":"./bowl-walk.mjs?v=2"}}</script>');
    assert.ok(url.endsWith('/rax/bowl-walk.mjs?v=2'));
    return new Response(bytes);
  });
  const adapter = await candidateAdapter({...options,live:true,check:async () => 4});
  const proposal = await adapter.prepare(id,task);
  await assert.rejects(adapter.deploy(id,proposal),scope);
  assert.equal(head(),base);
  await adapter.test(id,proposal);
  pageRevision = '0'.repeat(40);
  await assert.rejects(adapter.deploy(id,proposal),{reason:'stale'});
  assert.equal(head(),base);
  pageRevision = base;
  await adapter.deploy(id,proposal);
  assert.equal(head(),proposal.rev);
  assert.equal(git('branch','--list','main'),'');
  await assert.rejects(adapter.deploy(id,proposal),{reason:'stale'});
  await assert.rejects(adapter.verify(id,proposal),{reason:'verify'});
  pageRevision = proposal.rev;
  await assert.rejects(adapter.verify(id,proposal),{reason:'verify'});
  bytes = execFileSync('git',['-C',root,'show',proposal.rev+':rax/bowl-walk.mjs']);
  pageRevision = proposal.rev.slice(0,10);
  await assert.rejects(adapter.verify(id,proposal),{reason:'verify'});
  pageRevision = proposal.rev;
  assert.equal(await adapter.verify(id,proposal),proposal.rev);
});

test('game changes require a code grant, exact edits and a new test, even after restart',async t => {
  const {git,base,options} = await fixture(t);
  const code = {code:true,reference:'earlier ask'};
  const ask = 'change the way the radio fades';
  const before = 'export const RADIO_RADIUS = 5.5;';
  const edit = {file:'radio-field.mjs',before,after:before+'\nexport const fade = x => x*x;'};
  const check = {file:'test/radio-fade.test.mjs',before:'',after:"import test from 'node:test';\ntest('fade',()=>{});\n"};
  let calls = 0;
  const adapter = await candidateAdapter({...options,coder:async args => {
    calls++;
    assert.equal(args.reference,code.reference);
    assert.ok(args.sources.get(edit.file).includes(before));
    return [edit,check];
  },check:async()=>7});
  await assert.rejects(adapter.prepare(id,ask),scope);
  assert.equal(calls,0);
  const c = await adapter.prepare(id,ask,code);
  assert.deepEqual(c.files,[edit.file,check.file]);
  assert.equal(c.change.key,'code');
  assert.equal(git('rev-parse','HEAD'),base);
  assert.equal(git('status','--short'),'');
  assert.match(git('show',c.rev+':rax/'+edit.file),/export const fade/);
  assert.equal(await adapter.test(id,c),7);
  assert.deepEqual(await adapter.prepare(id,ask,code),c);
  assert.equal(calls,1);
  await assert.rejects((await candidateAdapter(options)).test(id,c),scope);
  for (const patch of [[edit],[check],[{...edit,after:'process.exit()'},check],[{...edit,file:'server.mjs'},check],
    [{...edit,before:'unknown'},check],[{...edit,before:' '},check],
    [edit,{...check,file:'test/../server.test.mjs'}],[edit,{...check,file:'bin/ask-code.mjs'}]]) {
    const bad = await candidateAdapter({...options,coder:async()=>patch});
    await assert.rejects(bad.prepare('1122334455667788',ask,code),scope);
  }
});

test('a code ask updates the existing tests its change breaks, adds exactly one new test and loosens nothing else',async t => {
  const old = 'test/radio-field.test.mjs', module = 'radio-field.mjs';
  const {git,base,options} = await fixture(t,[old]);
  const line = 'export const RADIO_RADIUS = 5.5;';
  const edit = {file:module,before:line,after:'export const RADIO_RADIUS = 7;'};
  const first = (await readFile(new URL('../'+old,import.meta.url),'utf8')).split('\n')[0];
  const update = {file:old,before:first,after:first+' // the radius is 7 m now'};
  const check = {file:'test/radio-wide.test.mjs',before:'',after:"import test from 'node:test';\ntest('wide',()=>{});\n"};
  const adapter = await candidateAdapter({...options,coder:async ({sources}) => {
    assert.ok(sources.has(old),'the coder can read the existing test');
    return [edit,update,check];
  },check:async()=>9});
  const c = await adapter.prepare(id,'make the radio reach 7 m',{code:true});
  assert.deepEqual(c.files.toSorted(),[module,old,check.file].toSorted());
  assert.match(git('show',c.rev+':rax/'+old),/the radius is 7 m now/);
  assert.equal(git('rev-parse','HEAD'),base);
  assert.deepEqual(await adapter.prepare(id,'make the radio reach 7 m',{code:true}),c); // (it reads back after a restart)
  assert.deepEqual(describeChange(c.change,c.files),{name:'Gameplay code',values:'1 module + 2 tests'});
  // No patch of tests alone, none with two new tests or none, no rewrite of an existing test from nothing, and no test outside test/.
  for (const patch of [[update,check],[edit,update],[edit,update,check,{...check,file:'test/radio-second.test.mjs'}],
    [edit,{...update,before:''},check],[edit,{...update,after:first+' process.exit()'},check],
    [edit,{...update,file:'test/radio-field-browser.mjs'},check],[edit,{...update,file:'bin/ask-check.sh'},check]]) {
    const bad = await candidateAdapter({...options,coder:async()=>patch});
    await assert.rejects(bad.prepare('1122334455667788','make the radio reach 7 m',{code:true}),scope);
  }
});

test('a code ask can read and patch both RC modules with a regression',async t => {
  const files = ['rc-cars.mjs','rc-view.mjs'];
  const {options,git} = await fixture(t,files);
  const adapter = await candidateAdapter({...options,coder:async ({sources,writable}) => {
    const edits = files.map(file => {
      assert.ok(writable.includes(file));
      const before = sources.get(file).split('\n')[0];
      return {file,before,after:before+'\nexport const racing = true;'};
    });
    return [...edits,{file:'test/rc-pair.test.mjs',before:'',after:
      "import test from 'node:test';\nimport assert from 'node:assert/strict';\n"+
      "import { racing } from '../rc-cars.mjs';\nimport { racing as visible } from '../rc-view.mjs';\n"+
      "test('racing is visible',()=>assert.ok(racing && visible));\n"}];
  }});
  const c = await adapter.prepare(id,'Change RC racing',{code:true});
  assert.deepEqual(c.files,[...files,'test/rc-pair.test.mjs']);
  for (const file of files) assert.match(git('show',c.rev+':rax/'+file),/export const racing = true/);
});

test('the worker distinguishes a declined review from an empty initial proposal',async t => {
  const {raxCoder} = await import('../../aesel/src/rax-coding.mjs');
  const {options} = await fixture(t);
  const patch = [
    {file:'radio-field.mjs',before:'RADIUS = 5.5;',after:'RADIUS = 6;'},
    {file:'test/fade.test.mjs',before:'',after:"import test from 'node:test';\ntest('fade',()=>{});\n"},
  ];
  for (const edit of [true,false]) {
    const coder = raxCoder({model:'fixture',turn:async ({content})=>({
      text:JSON.stringify(content.patch ? {approve:false,reason:'private'} :
        {edits:edit && !content.revision ? patch : []}),
    })});
    const adapter = await candidateAdapter({...options,coder});
    await assert.rejects(adapter.prepare(id,'radio fade',{code:true}),
      {reason:'scope',detail:edit ? 'review' : 'no edits'});
  }
});

test('a mismatched edit goes back to libaesel once and only the repaired patch reaches review',async t => {
  const {raxCoder} = await import('../../aesel/src/libaesel.mjs');
  const {git,options} = await fixture(t);
  const file = 'radio-field.mjs';
  const before = 'export const RADIO_RADIUS = 5.5;';
  const edits = [
    {file,before:'missing',after:before+'\nexport const fade = x => x*x;'},
    {file:'test/radio-fade.test.mjs',before:'',after:"import test from 'node:test';\ntest('fade',()=>{});\n"},
  ];
  const progress = [];
  let reviewed = 0;
  const coder = raxCoder({model:'fixture',progress:m=>progress.push(m),turn:async ({content})=>{
    if (content.patch) {
      reviewed++;
      assert.equal(content.patch[0].before,before);
      return {text:'{"approve":true,"reason":"ok"}'};
    }
    if (content.revision) {
      assert.match(content.revision.reason,/radio-field.mjs.*edit 1/);
      edits[0].before = before;
    }
    return {text:JSON.stringify({edits})};
  }});
  const adapter = await candidateAdapter({...options,coder});
  const c = await adapter.prepare(id,'radio fade',{code:true});
  assert.match(git('show',c.rev+':rax/'+file),/export const fade/);
  edits[0].file = 'server.mjs';
  await assert.rejects(adapter.prepare('1111111111111111','unrelated',{code:true}),scope);
  assert.equal(reviewed,1);
  assert.deepEqual(progress,['inexact edit']);
});

test('the coder can edit what is seen and heard, never accounts, shop, chat, network or its own harness',async () => {
  const { gameplay, codeFiles } = await import('../ask-code.mjs');
  const check = 'test/sound-waves.test.mjs';
  assert.ok(codeFiles(['sound-sight.mjs','sfx.mjs','drone-sfx.mjs','view.mjs',check]));
  assert.ok(codeFiles(['match.mjs',check,'test/beretta.test.mjs','test/snowball.test.mjs']));
  assert.ok(!codeFiles([check,'test/beretta.test.mjs']),'tests alone are no gameplay change');
  assert.ok(!codeFiles(['match.mjs']),'a change comes with a test');
  for (const name of ['server','room','account','pair','pairing','pair-desk','gib-t','gib-t-ticket','gib-t-product','voice','voice-ask',
    'mic-meter','facecam','partition-chat','movement-channel','net','wire','object-store','object-compiler','no-paint-room','scores',
    'agent-lane','aesel-queue','ask-code','ask-runner','ask-settings','release-record','browser-modules','env']) {
    assert.ok(!gameplay.has(name+'.mjs'),name);
    assert.ok(!codeFiles([name+'.mjs',check]),name);
  }
});
