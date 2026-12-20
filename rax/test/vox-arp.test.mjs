import test from 'node:test';
import assert from 'node:assert/strict';
import { SPEECH_HOLD } from '../hud.mjs';
import { voxArp } from '../vox-arp.mjs';
import { voiceURL, decodeVoice } from '../vox-fetch.mjs';
import { chatSong } from '../vox-song.mjs';
import { commentVoice, externalChat } from '../comment-voice.mjs';

function level(samples, rate, hz) {
  const amp = f => samples.reduce((sum, x, i) => sum + x * f(i * 2 * Math.PI * hz / rate), 0);
  return Math.hypot(amp(Math.sin), amp(Math.cos)) * 2 / samples.length;
}

test('a steady vowel gains G, B, D, G in order while the original voice remains dominant', () => {
  for (const rate of [24000, 44100, 48000]) {
    const vowel = Float32Array.from({ length: rate }, (_, i) => .24 * Math.sin(2 * Math.PI * 117 * i / rate));
    assert.equal(voxArp(vowel, rate), vowel);
    assert.equal(vowel.length, rate);
    const pitches = [196, 246.94, 293.66, 392];
    for (const [step, hz] of pitches.entries()) {
      const region = vowel.slice((step + .14) * rate / 8, (step + .94) * rate / 8);
      const levels = pitches.map(note => level(region, rate, note));
      assert.equal(pitches[levels.indexOf(Math.max(...levels))], hz);
      assert.ok(levels[step] > .007);
      assert.ok(level(region, rate, 117) > .18);
    }
  }
});

test('no time stretch, independent calls, quiet pauses, headroom at full scale', () => {
  const samples = new Float32Array(48000);
  for (let i = 12000; i < 24000; i++) samples[i] = Math.sin(2 * Math.PI * 185 * i / 48000);
  const pitched = voxArp(samples.slice(), 48000);
  assert.deepEqual(pitched, voxArp(samples.slice(), 48000));
  assert.equal(pitched.length, samples.length);
  assert.ok(pitched.every(x => Math.abs(x) < .891));
  assert.ok(pitched.slice(0, 11400).every(x => !x));
  assert.ok(pitched.slice(25000).every(x => Math.abs(x) < .0001));
  assert.ok(pitched.slice(12000, 12100).some(x => Math.abs(x) > .5));
  assert.ok(voxArp(new Float32Array(48000), 48000).every(x => !x));
});

import { readFileSync } from 'node:fs';
import { runInNewContext } from 'node:vm';

test('both singers hear their own take, while guest names and viewer tags stay spoken', async () => {
  const client = readFileSync(new URL('../client.mjs', import.meta.url), 'utf8');
  const source = client.slice(client.indexOf('let voxLine = null;'), client.indexOf('function voxFrame('));
  const prepared = [], played = [];
  const playback = runInNewContext(source + '\nvoxPlay', {
    window: {}, document: { addEventListener() {} }, commentVoice, externalChat,
    seat: 0, members: [], room: undefined,
    decodeVoice: async () => ({ who:'spoken', duration:1 }),
    chatSong: async (_, vox, ahead, who) => {
      prepared.push(who);
      return { buffer:{ who, duration:1.5 }, sourceTime:t => t / 1.5 };
    },
    sfx: { ready:true, speech({who}, mouth, options) {
      played.push([who, options.stress]);
      return { stop() {} };
    } },
  });
  const line = { seat:0, vox:{ audio:'same', words:[{w:'hey',s:.12,e:.7}] } };
  await playback({ ...line, name:'cheese' });
  await playback({ ...line, handle:'jeffrey', seat:-1 });
  await playback({ ...line, handle:'cheese', source:'tiktok' });
  await playback({ ...line, handle:'ChEeSe' });
  await playback({ ...line, handle:'cheese', seat:1 });
  await playback({ ...line, handle:'JEFFREY' });
  assert.deepEqual(prepared, ['cheese','jeffrey']);
  assert.deepEqual(played, [
    ['spoken',undefined], ['spoken',undefined], ['spoken',undefined],
    ['cheese',.12], ['cheese',.12], ['jeffrey',.12],
  ]);
});

test('without the singer, only seated host playback gets the harmony, exactly once across replays', async () => {
  const client = readFileSync(new URL('../client.mjs', import.meta.url), 'utf8');
  const source = client.slice(client.indexOf('let voxLine = null;'), client.indexOf('function voxFrame('));
  const mixes = [], volumes = [];
  const playback = runInNewContext(source + '\nvoxPlay', {
    window: {}, document: { hidden: false, addEventListener() {} }, commentVoice, externalChat,
    seat: -1, player: null, snapshot: null, members: [], room: undefined,
    decodeVoice, chatSong,
    sfx: { ready: true, audio: { decodeAudioData: () => Promise.resolve({
      numberOfChannels: 1, sampleRate: 48000, getChannelData: () => new Float32Array(1000),
    }) }, speech: (_, at, {volume}) => { volumes.push(volume); return { stop() {} }; } },
    voxArp: (_, rate, midi, mix) => mixes.push(mix),
  });
  const line = { handle: 'jeffrey', seat: 0, vox: { audio: 'data:audio/mpeg;base64,AA==', words: [] }, text: 'hello' };
  await playback({ ...line, seat: -1 });
  await playback({ ...line, handle: 'viewer' });
  assert.deepEqual(mixes, []);
  await playback(line);
  await playback({ ...line });
  assert.deepEqual(mixes, [.18]);
  assert.deepEqual(volumes, [1, 1, .56, .56]);
});

test('only natural completion leaves a brief caption, with no playing voice', async () => {
  const client = readFileSync(new URL('../client.mjs', import.meta.url), 'utf8');
  const source = client.slice(client.indexOf('let voxLine = null;'), client.indexOf('const SEAT_NOTICE_MS'));
  const line = { seat: 0, text: 'hey', vox: { audio: 'data:audio/mpeg;base64,AA==', words: [{ w: 'hey', s: 0, e: .5 }] } };
  let seconds = .4;
  const player = runInNewContext(source + '\n({ voxPlay, voxFrame, tail: () => captionTail, voice: () => voxLine })', {
    window: {}, document: { hidden: false, addEventListener() {} }, commentVoice, externalChat,
    seat: -1, player: null, snapshot: null, members: [], room: undefined, chatLog: [line],
    voxWordAt: () => 0, SPEECH_HOLD,
    decodeVoice,
    sfx: { ready: true, audio: { decodeAudioData: async () => ({ duration: .6 }) },
      speech: () => ({ time: () => seconds, stop() {} }) },
  });
  await player.voxPlay(line);
  player.voxFrame(400);
  seconds = -1;
  player.voxFrame(600);
  assert.equal(player.voice(), null);
  assert.equal(player.tail().line, line);
  player.voxFrame(501 + SPEECH_HOLD * 1000);
  assert.equal(player.tail(), null);
  await player.voxPlay(line);
  player.voxFrame(1500);
  assert.ok(player.tail());
  await player.voxPlay(line);
  assert.equal(player.tail(), null);
  await player.voxPlay(line);
  assert.equal(player.voice(), null);
  assert.equal(player.tail(), null);
});

test('out-of-order speech leaves replay available without interrupting a newer line', () => {
  const client = readFileSync(new URL('../client.mjs', import.meta.url), 'utf8');
  const source = client.slice(client.indexOf("if (data.type === 'voiced'"), client.indexOf('const tvSocket ='));
  const document = {hidden:false};
  const chatLog = ['first', 'second', 'hidden'].map(voiceId => ({seat:0, text:'line', voiceId}));
  const plays = [];
  const deliver = runInNewContext('(data) => { ' + source + ' }', {
    hearStudio:true, externalChat,
    document, CHAT_MAX:140, chatLog, performance, room:undefined, socket:{}, sfx:{ready:true}, voiceURL, voxLine:null, voxQueue:[], voxPlay:line => plays.push(line.voiceId),
  });
  for (const voiceId of ['second', 'first']) deliver({
    type:'voiced', seat:0, text:'line', voiceId,
    audio:'https://art.aesthetic.computer/tts-cache/' + voiceId, words:[{w:'line',s:0,e:.5}],
  });
  assert.deepEqual(plays, ['second']);
  assert.ok(chatLog[0].vox.audio.endsWith('/first'));
  assert.ok(chatLog[1].vox.audio.endsWith('/second'));
  document.hidden = true;
  deliver({type:'voiced', seat:0, text:'line', voiceId:'hidden',
    audio:'https://art.aesthetic.computer/tts-cache/hidden', words:[{w:'line',s:0,e:.5}]});
  assert.deepEqual(plays, ['second']);
  assert.ok(chatLog[2].vox.audio.endsWith('/hidden'));
});
