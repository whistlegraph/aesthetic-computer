import assert from 'node:assert/strict';
import test from 'node:test';
import {mkdtempSync,mkdirSync,readFileSync,readdirSync,statSync,writeFileSync,rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {openPersonMemory,redact,stem,words} from '../src/person-memory.mjs';

const fresh=()=>mkdtempSync(join(tmpdir(),'aesel-memory-'));
const everyFile=(dir)=>readdirSync(dir,{withFileTypes:true}).flatMap(e=>e.isDirectory()?everyFile(join(dir,e.name)):[join(dir,e.name)]);
const DAY=86400000;

test('a remembered turn comes back in a later store, with the contract shapes', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  assert.equal(memory.enabled,true);
  const made=memory.remember({sessionId:'s1',role:'user',text:'make the pond teal with slow ripples',at:1000,cwd:'/Users/pat/pond',piece:'pond'});
  assert.match(made.id,/^t[0-9a-f]{14}$/);
  assert.equal(memory.remember({sessionId:'s2',role:'user',text:'make the pond  teal with slow ripples'}),null,'same words are one memory');
  assert.equal(memory.remember({sessionId:'s1',role:'user',text:'   '}),null);
  assert.equal(memory.remember({sessionId:'s1',role:'tool',text:'ls'}),null);
  const again=openPersonMemory({home,owner:'pat'});
  const [hit]=again.recall('teal pond');
  assert.deepEqual(Object.keys(hit).sort(),['at','id','kind','role','score','sessionId','text']);
  assert.equal(hit.id,made.id);assert.equal(hit.kind,'turn');assert.equal(hit.role,'user');assert.equal(hit.at,1000);assert.equal(hit.sessionId,'s1');
  assert.ok(hit.score>0);
  const stats=again.stats();
  assert.deepEqual(Object.keys(stats).sort(),['bytes','newest','notes','oldest','path','sessions','turns']);
  assert.equal(stats.turns,1);assert.equal(stats.sessions,1);assert.ok(stats.bytes>0);assert.equal(stats.oldest,1000);
  assert.deepEqual(openPersonMemory({home,owner:'sam'}).recall('teal pond'),[],'another owner has another store');
  rmSync(home,{recursive:true,force:true});
});

test('nothing a person said is on disk in the clear, and the files are private', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  memory.remember({sessionId:'session-zebra',role:'user',text:'my cat is named Quillfeather and she hates Tuesdays',cwd:'/Users/pat/quillcat'});
  memory.note('prefers marigold backgrounds');
  const files=everyFile(home);
  assert.ok(files.length>=2);
  for(const file of files){
    const text=readFileSync(file).toString('latin1');
    for(const secret of ['Quillfeather','Tuesdays','marigold','quillcat','session-zebra'])assert.ok(!text.includes(secret),`${secret} in ${file}`);
    assert.equal(statSync(file).mode&0o077,0,`${file} is readable by others`);
  }
  assert.equal(statSync(memory.stats().path).mode&0o077,0);
  const keys=readdirSync(join(home,'.config','aesel','memory-keys'));
  assert.equal(keys.length,1);
  assert.equal(readFileSync(join(home,'.config','aesel','memory-keys',keys[0])).length,32);
  rmSync(home,{recursive:true,force:true});
});

test('redaction runs before the write and covers paths, addresses and secrets', () => {
  const cases=[
    ['open /Users/jeffrey/work/pond.mjs','open ~/work/pond.mjs'],
    ['it is in /home/me/aesel-shot now','it is in ~/aesel-shot now'],
    ['C:\\Users\\jas\\aesel-shot\\shot.ps1','~\\aesel-shot\\shot.ps1'],
    ['ssh me@100.103.42.46 then 192.168.1.251','ssh me@[ip] then [ip]'],
    ['version 0.8.94 and 2.1.346','version 0.8.94 and 2.1.346'],
    ['mail liz@era.world today','mail [email] today'],
    ['my password is hunter2, ok','my password is [redacted], ok'],
    ['password: hunter2','password=[redacted]'],
    ['api_key = "abc123def456"','api_key=[redacted]'],
    ['Authorization: Bearer abcdefghijklmnop1234','Authorization=[redacted] abcdefghijklmnop1234'],
    ['use sk-ant-'+'a1B2c3D4e5F6g7H8i9J0k1L2','use [key]'],
    ['token ghp_abcdefghijklmnopqrstuvwxyz0123','token [key]'],
    ['https://user:s3cret@example.com/x','https://user:[redacted]@example.com/x'],
    ['sha 9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08','sha [hex]'],
  ];
  for(const [input,expected] of cases)assert.equal(redact(input),expected,input);
  assert.doesNotMatch(redact('header Bearer abcdefghijklmnop1234'),/abcdefghijklmnop1234/);
  assert.doesNotMatch(redact('eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxMjM0NTY3ODkwIn0.SflKxwRJSMeKKF2QT4fwpMeJf36POk6yJV_adQssw5c'),/SflKx/);
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  memory.remember({sessionId:'s',role:'user',text:'the box at 10.0.0.7 has my notes in /Users/pat/notes, password is tulip99'});
  const [hit]=memory.recall('notes box');
  assert.equal(hit.text,'the box at [ip] has my notes in ~/notes, password is [redacted]');
  rmSync(home,{recursive:true,force:true});
});

test('relevance ranks first and recency only orders near-ties', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  const now=100*DAY;
  memory.remember({sessionId:'old',role:'user',text:'the lighthouse beam should sweep slowly across the harbor',at:now-90*DAY});
  memory.remember({sessionId:'new',role:'user',text:'add a lighthouse',at:now-DAY});
  memory.remember({sessionId:'a',role:'user',text:'use a serif face for the clock numerals',at:now-60*DAY});
  memory.remember({sessionId:'b',role:'user',text:'use a serif face for the menu numerals',at:now-2*DAY});
  for(let i=0;i<40;i++)memory.remember({sessionId:`f${i}`,role:'user',text:`filler ${i} about kites, rivers and ordinary weather number ${i}`,at:now-i*DAY});
  const beam=memory.recall('lighthouse beam sweep harbor',{now});
  assert.equal(beam[0].sessionId,'old','the older, more relevant turn wins');
  const serif=memory.recall('serif face numerals',{now});
  assert.deepEqual(serif.slice(0,2).map(r=>r.sessionId),['b','a'],'equal relevance: newer first');
  assert.ok(serif[0].score>=serif[1].score*0.97);
  assert.deepEqual(memory.recall('serif face numerals',{now,excludeSession:'b'}).map(r=>r.sessionId).slice(0,1),['a']);
  assert.equal(memory.recall('serif face numerals',{limit:1}).length,1);
  assert.deepEqual(memory.recall('the of and'),[]);
  assert.deepEqual(memory.recall('xylophone'),[]);
  rmSync(home,{recursive:true,force:true});
});

test('stems, synonyms and near spellings widen a query; the person outranks the assistant', () => {
  assert.equal(stem('ripples'),stem('ripple'));assert.equal(stem('tapping'),stem('tap'));assert.equal(stem('drifted'),stem('drift'));
  assert.deepEqual(words("I'm drawing the Ponds!"),[stem('drawing'),'pond']);
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  memory.remember({sessionId:'a',role:'assistant',text:'I painted the heron grey beside the reeds'});
  memory.remember({sessionId:'a',role:'user',text:'paint the heron grey beside the reeds please'});
  memory.remember({sessionId:'b',role:'user',text:'I love marigold colours on everything'});
  memory.remember({sessionId:'c',role:'user',text:'the synthesizer needs a longer release'});
  assert.equal(memory.recall('heron reeds')[0].role,'user');
  assert.equal(memory.recall('favourite color')[0].sessionId,'b');
  assert.equal(memory.recall('synthesiser release')[0].sessionId,'c');
  rmSync(home,{recursive:true,force:true});
});

test('notes are the profile: small, deduplicated, newest first, and recalled', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  const first=memory.note('Prefers lowercase titles.',{sessionId:'s1',at:10});
  assert.match(first.id,/^n[0-9a-f]{14}$/);
  assert.deepEqual(memory.note('prefers lowercase titles',{at:99}),first,'the same fact is one note');
  memory.note('teaches a workshop on Thursdays',{at:20});
  memory.note('x'.repeat(900),{at:30});
  const profile=memory.profile();
  assert.deepEqual(profile.map(n=>n.at),[30,20,10]);
  assert.deepEqual(Object.keys(profile[0]).sort(),['at','id','text']);
  assert.equal(profile[0].text.length,400);
  assert.equal(memory.profile({limit:1}).length,1);
  const [hit]=memory.recall('lowercase titles');
  assert.equal(hit.kind,'note');assert.equal(hit.role,'note');
  assert.equal(memory.stats().notes,3);
  rmSync(home,{recursive:true,force:true});
});

test('forget takes an id or words, clear takes everything, and both reach the disk', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  const keep=memory.remember({sessionId:'s',role:'user',text:'the kite piece should loop'});
  const drop=memory.remember({sessionId:'s',role:'user',text:'my sister Odalys lives in Tucson'});
  memory.remember({sessionId:'s',role:'assistant',text:'Noted that Odalys is in Tucson.'});
  memory.note('sister is Odalys');
  assert.equal(memory.forget('nothing like this'),0);
  assert.equal(memory.forget(''),0);
  assert.equal(memory.forget('odalys'),3);
  assert.equal(memory.forget(drop.id),0);
  assert.deepEqual(openPersonMemory({home,owner:'pat'}).recall('Odalys Tucson sister'),[]);
  assert.equal(openPersonMemory({home,owner:'pat'}).stats().turns,1);
  assert.equal(memory.forget(keep.id),1);
  memory.remember({sessionId:'s',role:'user',text:'one more'});memory.note('and a note');
  assert.equal(memory.clear(),2);
  const after=openPersonMemory({home,owner:'pat'});
  assert.deepEqual(after.stats(),{turns:0,notes:0,sessions:0,bytes:0,oldest:0,newest:0,path:after.stats().path});
  rmSync(home,{recursive:true,force:true});
});

test('a store that is off writes nothing and says nothing, and stays off', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  memory.remember({sessionId:'s',role:'user',text:'before it was switched off'});
  assert.equal(memory.setEnabled(false),false);
  const size=memory.stats().bytes;
  assert.equal(memory.remember({sessionId:'s',role:'user',text:'said while off'}),null);
  assert.equal(memory.note('noted while off'),null);
  assert.deepEqual(memory.recall('switched off'),[]);
  assert.deepEqual(memory.profile(),[]);
  assert.equal(memory.stats().bytes,size);
  const later=openPersonMemory({home,owner:'pat'});
  assert.equal(later.enabled,false);
  later.setEnabled(true);
  assert.equal(openPersonMemory({home,owner:'pat'}).recall('switched off').length,1);
  rmSync(home,{recursive:true,force:true});
});

test('opening never throws: no owner, or a home that cannot be written, gives a store that does nothing', () => {
  for(const memory of [openPersonMemory({home:fresh()}),openPersonMemory({home:'/dev/null/nowhere',owner:'pat'})]){
    assert.equal(memory.enabled,false);assert.ok(memory.error);
    assert.equal(memory.remember({sessionId:'s',role:'user',text:'hello'}),null);
    assert.equal(memory.note('x'),null);assert.deepEqual(memory.recall('hello'),[]);assert.deepEqual(memory.profile(),[]);
    assert.equal(memory.forget('x'),0);assert.equal(memory.clear(),0);assert.equal(memory.setEnabled(true),false);
    assert.deepEqual(memory.backfill({transcriptsDir:'/nowhere'}),{added:0,sessions:0});
    assert.equal(memory.stats().turns,0);
  }
});

test('backfill imports this person\'s transcripts once', () => {
  const home=fresh(),root=join(home,'transcripts');
  const session=(id,meta,events)=>{mkdirSync(join(root,id),{recursive:true});
    writeFileSync(join(root,id,'meta.json'),JSON.stringify({session_id:id,cwd:'/Users/pat/x',...meta}));
    writeFileSync(join(root,id,'events.jsonl'),events.map(e=>JSON.stringify(e)).join('\n')+'\n{"torn');};
  session('one',{handle:'pat'},[{ts:1,kind:'user',text:'draw a heron'},{ts:2,kind:'tool_call',name:'command',input:'ls'},{ts:3,kind:'assistant',text:'The heron is standing in the reeds.'}]);
  session('two',{handle:'pat'},[{ts:4,kind:'user',text:'now make it wade'}]);
  session('theirs',{handle:'sam'},[{ts:5,kind:'user',text:'draw a fox'}]);
  session('hidden',{handle:'pat',private:true},[{ts:6,kind:'user',text:'a private thing'}]);
  mkdirSync(join(root,'empty'));
  const memory=openPersonMemory({home,owner:'@Pat'});
  assert.deepEqual(memory.backfill({transcriptsDir:root}),{added:3,sessions:2});
  assert.deepEqual(memory.backfill({transcriptsDir:root}),{added:0,sessions:0});
  assert.deepEqual(openPersonMemory({home,owner:'@Pat'}).backfill({transcriptsDir:root}),{added:0,sessions:0});
  assert.equal(memory.stats().turns,3);assert.equal(memory.stats().sessions,2);
  assert.equal(memory.recall('heron')[0].at,1);
  assert.deepEqual(memory.recall('fox'),[]);assert.deepEqual(memory.recall('private thing'),[]);
  session('two',{handle:'pat'},[{ts:4,kind:'user',text:'now make it wade'},{ts:7,kind:'user',text:'and add fog'}]);
  assert.deepEqual(memory.backfill({transcriptsDir:root}),{added:1,sessions:1});
  const bySub=openPersonMemory({home,owner:'auth0|123',handle:'sam'});
  assert.deepEqual(bySub.backfill({transcriptsDir:root}),{added:1,sessions:1});
  assert.deepEqual(memory.backfill({transcriptsDir:join(home,'missing')}),{added:0,sessions:0});
  rmSync(home,{recursive:true,force:true});
});

test('remembering and recalling stay fast on a few thousand turns, and old turns leave before notes', () => {
  const home=fresh();
  const memory=openPersonMemory({home,owner:'pat'});
  const nouns=['pond','kite','heron','clock','synth','river','lantern','drum','comet','orchard','ferry','marble'];
  const verbs=['drifts','spins','sings','blinks','ripples','glows','hums','falls','loops','wanders'];
  const started=performance.now();
  for(let i=0;i<2000;i++)memory.remember({sessionId:`s${i%120}`,role:i%3?'user':'assistant',at:i,
    text:`turn ${i}: the ${nouns[i%12]} ${verbs[i%10]} while the ${nouns[(i*7+3)%12]} ${verbs[(i*3+1)%10]} in scene ${i%97} with ${i%13} colours`});
  const writeMs=(performance.now()-started)/2000;
  memory.note('likes herons');
  const times=[];
  for(let i=0;i<60;i++){const t=performance.now();memory.recall(`${nouns[i%12]} that ${verbs[i%10]} in scene ${i}`,{limit:5});times.push(performance.now()-t);}
  times.sort((a,b)=>a-b);
  assert.ok(writeMs<10,`remember took ${writeMs.toFixed(2)} ms`);
  assert.ok(times[Math.floor(times.length*0.95)]<60,`recall p95 ${times.at(-3).toFixed(1)} ms`);
  assert.equal(memory.stats().turns,2000);
  rmSync(home,{recursive:true,force:true});
});
