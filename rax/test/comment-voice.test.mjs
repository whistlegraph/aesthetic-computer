import test from 'node:test';
import assert from 'node:assert/strict';
import { commentVoice } from '../comment-voice.mjs';
test('only short external lines use a local voice and yield to player speech', () => {
  let t = 0, interrupted = 0;
  const heard = [], voices = [{ lang: 'en-US', localService: false }];
  const voice = commentVoice({
    SpeechSynthesisUtterance: class { constructor(text) { this.text = text; } },
    speechSynthesis: { getVoices: () => voices, speak: line => heard.push(line), cancel: () => interrupted++ },
  }, () => t);
  const msg = { type:'said', seat:-1, source:'tiktok', text:'nice painting' };
  voice.say(msg, 1);
  assert.equal(heard.length, 0);
  voices.push({ lang:'en-US', localService:true });
  for (const bad of [{handle:'jeffrey'}, {seat:0}, {source:null}, {text:'spam.com'}, {text:'a'.repeat(90)}])
    voice.say({...msg, ...bad}, 1);
  voice.say(msg, 0);
  assert.equal(heard.length, 0);
  voice.say(msg, .5);
  assert.equal(heard[0].voice, voices[1]);
  assert.equal(heard[0].volume, .325);
  voice.stop();
  voice.stop();
  assert.equal(interrupted, 1);
  voice.say({...msg, text:'hello'}, 1);
  t += 8100;
  voice.say(msg, 1);
  assert.equal(heard.length, 1);
  voice.say({...msg, text:'hello'}, 1);
  assert.equal(heard.length, 2);
});
