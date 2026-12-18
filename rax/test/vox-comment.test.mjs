import test from 'node:test';
import assert from 'node:assert/strict';
import { createChatVoices } from '../vox-line.mjs';
import { localComments } from '../vox-comment.mjs';
import { commentLine } from '../comment-voice.mjs';

const msg = { type:'said', source:'tiktok', seat:-1, name:'TikTok @Luna', text:'Take the blue ramp!' };
test('viewer audio is keyed by tag and never invokes a player provider, even for a matching name', async t => {
  let paid = 0;
  const renders = [];
  const voices = createChatVoices(async () => { paid++; }, async (spec, audio) => {
    renders.push(spec);
    return {voice:{audio},bytes:Buffer.from(spec.name)};
  });
  t.after(() => voices.close());
  const a = voices.request(msg), b = voices.request({...msg,name:'TikTok @jeffrey'});
  assert.notEqual(a.voiceId,b.voiceId);
  assert.equal(voices.request(msg).line,a.line);
  for (const invalid of [{text:'+1 👋'}, {seat:1}, {handle:'jeffrey'}, {text:'[bad]'}, {text:'www.spam.test'}])
    assert.deepEqual(voices.request({...msg,...invalid}),{});
  assert.deepEqual(renders.map(r=>r.tag),['Luna','jeffrey']);
  assert.equal(paid,0);
  assert.equal((await voices.clip(b.voiceId)).toString(),'jeffrey');
  assert.equal((await a.line).audio,'vox/'+a.voiceId);
  assert.equal(localComments('/missing-voice'),null);
  assert.equal(commentLine({...msg,name:'TikTok @💜'}).tag,'Viewer');
});

test('no retry, provider fallback or playable clip on a local error or lost camera', async t => {
  let paid = 0, attempts = 0;
  const v = createChatVoices(async () => { paid++; }, async () => {
    if (!attempts++) throw Error('unavailable');
    return {voice:{},bytes:Buffer.alloc(45)};
  });
  t.after(()=>v.close());
  const error=v.request(msg);
  assert.equal(await error.line,null);
  assert.equal(await v.clip(error.voiceId),null);
  const gone=v.request(msg,()=>false);
  assert.equal(await gone.line,null);
  assert.equal(await v.clip(gone.voiceId),null);
  assert.deepEqual([attempts,paid],[2,0]);
});

const read = localComments();
test('installed eSpeak NG produces distinct tagged WAVs with caption timings after the name',
  {skip:!read && 'needs eSpeak NG'}, async t => {
  const v=createChatVoices(null,read);
  t.after(()=>v.close());
  const render=async name=>{
    const {line,voiceId}=v.request({...msg,name:'TikTok @'+name});
    const {duration,words}=await line, bytes=await v.clip(voiceId);
    assert.equal(bytes.readUInt32LE(4),bytes.length-8);
    assert.equal(bytes.readUInt32LE(40),bytes.length-44);
    assert.equal(bytes.readUInt32LE(24),22050);
    assert.ok(duration>1 && duration<6);
    assert.deepEqual(words.map(w=>w.w),msg.text.split(' '));
    assert.ok(words[0].s>.15 && Math.abs(words.at(-1).e-duration)<1e-5);
    assert.ok(bytes.subarray(44).some(x=>x));
    return bytes;
  };
  assert.notDeepEqual(await render('Luna'),await render('Scout'));
});
