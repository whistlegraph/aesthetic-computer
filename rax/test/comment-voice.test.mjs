import test from 'node:test';
import assert from 'node:assert/strict';
import { commentLine, commentProfile, commentVoice } from '../comment-voice.mjs';
test('safe external lines wait for a local voice and yield to player speech', () => {
  let t = 0, interrupted = 0;
  const heard = [], voices = [{ lang: 'en-US', localService: false }];
  const voice = commentVoice({
    SpeechSynthesisUtterance: class { constructor(text) { this.text = text; } },
    speechSynthesis: { getVoices: () => voices, speak: line => heard.push(line), cancel: () => interrupted++ },
  }, () => t);
  const msg = { type:'said', seat:-1, source:'tiktok', text:'nice painting' };
  voice.say({...msg,text:'remote only'}, 1);
  assert.equal(heard.length, 0);
  voice.stop();
  voices.push({ lang:'en-US', localService:true });
  for (const bad of [{handle:'jeffrey'}, {seat:0}, {source:null}, {text:'spam.com'}, {text:'a'.repeat(90)},
    {lineId:'already voiced'}, {text:'+1 👋'}, {text:'[[hi]]'}, {text:'<voice>'}, {text:'some words '.repeat(15)}])
    voice.say({...msg, ...bad}, 1);
  voice.say(msg, 0);
  assert.equal(heard.length, 0);
  voice.say(msg, .5);
  assert.equal(heard[0].voice, voices[1]);
  assert.equal(heard[0].volume, .325);
  voice.stop();
  voice.stop();
  assert.equal(interrupted, 1);
  t += 8100;
  voice.say(msg, 1);
  assert.equal(heard.length, 1);
  voice.say({...msg, text:'hello'}, 1);
  assert.equal(heard.length, 2);
});

test('different viewers can say the same words in sequence, with stable tags and no stale replay', () => {
  let now = 0;
  const heard = [], voices = Array.from({length:8}, (_, id) => ({id,lang:'en-US',localService:true}));
  const voice = commentVoice({
    SpeechSynthesisUtterance: class { constructor(text) { this.text = text; } },
    speechSynthesis: { getVoices: () => voices, speak: line => heard.push(line), cancel() {} },
  }, () => now);
  const msg = { type:'said', seat:-1, source:'tiktok', name:'TikTok @Luna', text:'hello' };
  const scout = {...msg,name:'TikTok @Scout'};
  assert.deepEqual(commentProfile('Luna'), commentProfile('luna'));
  assert.notDeepEqual(commentProfile('Luna'), commentProfile('Scout'));
  assert.equal(commentLine({...msg,name:'TikTok @🌟'}).tag,'Viewer');
  voice.say(msg,1);
  voice.say(msg,1);
  voice.say(scout,1);
  voice.say({...msg,text:'this message will expire'},1);
  assert.equal(heard.length,1);
  heard[0].onend();
  assert.deepEqual(heard.map(l=>l.text),['Luna says, hello','Scout says, hello']);
  assert.equal(heard[0].voice.id,commentProfile('Luna').voice);
  assert.equal(heard[1].voice.id,commentProfile('Scout').voice);
  now=21000;
  heard[1].onend();
  assert.equal(heard.length,2);
});
