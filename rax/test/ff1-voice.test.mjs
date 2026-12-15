import assert from 'node:assert/strict';
import { overheadChat, activeSpeechWord } from '../hud.mjs';
import test from 'node:test';
import { runInNewContext } from 'node:vm';
import * as voice from '../voice-ask.mjs';
import { AeselQueue } from '../aesel-queue.mjs';
import { AgentLane } from '../agent-lane.mjs';

const source = '(' + voice.connectFF1Voice.toString() + ')';
function playback() {
  let now = 1;
  const sent = [], buttons = Array.from({length: 18}, () => ({pressed: false}));
  const session = { grant: 'test', handle: 'jeffrey', status: 204, connected: true };
  const page = {
    raxMicrophoneGrant: () => session.grant,
    rax: {
      state: () => ({ connected: session.connected, you: { handle: session.handle } }),
      say: text => { sent.push(text); return { ok: true }; },
    },
    addEventListener() {}, removeEventListener() {},
  };
  const document = {
    body: { append() {} },
    createElement: () => ({ style: {}, append() {}, remove() {}, setAttribute() {} }),
  };
  const attach = runInNewContext(source, {
    ...voice, words: text => text.toLowerCase().replace(/[^a-z ]/g, "").trim().split(/ +/), window: page, top: page, location: {origin:'https://rax.ac'}, document,
    navigator: { getGamepads: () => [null, { connected: true, mapping: 'standard', buttons }] },
    performance: { now: () => now, timeOrigin: 100, getEntriesByType: () => [{ type: 'reload' }] },
    Date: { now: () => now }, AbortSignal, fetch: async () => ({ status: session.status }),
    setTimeout: () => 1, clearTimeout() {},
  });
  const connect = async options => {
    const receive = await attach(options, { ask: text => sent.push('aesel ' + text), update() {}, cue() {} });
    return receive && (data => receive({ final: !!data.text, ...data }));
  };
  return { connect, sent, session, buttons, document, tick: ms => { now += ms; } };
}

test('the keeper and the server must both authorize capture', async () => {
  for (const invalid of [{ grant: null }, { connected: false }, { handle: 'guest' }, { status: 403 }]) {
    const p = playback();
    Object.assign(p.session, invalid);
    assert.equal(await p.connect({ start: true }), undefined);
  }
  for (const revoke of [p => p.session.grant = 'replacement', p => p.session.status = 403,
                        p => p.document.hidden = true, p => p.session.connected = false]) {
    const p = playback(), update = await p.connect({ start: true });
    revoke(p);
    assert.equal(await update({ text: 'Aesel add rain' }), null);
    assert.deepEqual(p.sent, []);
  }
});

test('status check allows only the read-only command', async () => {
  const p = playback(), update = await p.connect({ start: true, check: true });
  for (const text of ['Easel, change the sky.', 'Aesel stop', 'EZL, status.']) await update({text});
  assert.deepEqual(p.sent, ['aesel status']);
});

test('one addressed request reaches a local queue, with no ambient speech or cancelled requests', async () => {
  const p = playback(), update = await p.connect({ start: true });
  for (const text of ['a sound', 'I mention Aesel here', 'Aesel, cancel', 'Easel.', 'Make it blue.']) {
    await update({text});
  }
  assert.deepEqual(p.sent, ['aesel make it blue']);
  const queue = new AeselQueue();
  const lane = new AgentLane({ queue, keeps: h => h === 'jeffrey', sendTab() {} });
  assert.equal(lane.mission({ signedIn: true, accountId: 'local', handle: 'jeffrey' }, p.sent[0]), true);
  assert.deepEqual(queue.list().map(a => a.task), ['make it blue']);
  assert.equal((await update({text:'Aesel, voice off.'})).enabled, false);
  await update({text:'Aesel add rain'});
  assert.equal(p.sent.length, 1);
});

test('R3 alone toggles once, the debug chord cannot arm, and a reload preserves the idle deadline', async () => {
  const p = playback(), update = await p.connect({ start: false });
  p.buttons[11].pressed = p.buttons[10].pressed = true;
  await update({});
  p.buttons[10].pressed = false;
  p.tick(2000);
  assert.equal((await update({})).enabled, false);
  p.buttons[11].pressed = false;
  await update({});
  p.buttons[11].pressed = true;
  await update({});
  p.tick(1300);
  const on = await update({});
  assert.ok(on.enabled);
  p.tick(1300);
  assert.ok((await update({})).enabled);
  p.buttons[11].pressed = false;
  const resume = await p.connect({ start: true, resume: on.deadline, previous: 99 });
  assert.equal((await resume({})).deadline, on.deadline);
  p.tick(voice.IDLE_MS);
  assert.equal((await resume({})).enabled, false);
});

test('interim words update both subtitle positions without sending to the room', async () => {
  const p = playback(), update = await p.connect({ start: true });
  await update({ text: 'Easel change the', final: false });
  assert.deepEqual(p.sent, []);
  const live = new voice.LiveSpeech();
  live.hear('hello', 100);
  live.hear('hello there', 300);
  const vox = live.frame(330, 'origin', 0, 'jeffrey');
  assert.equal(activeSpeechWord(vox), 'there');
  assert.equal(overheadChat({ lines: [], vox }, 'origin', { seat: 0, handle: 'jeffrey' }).text, 'there');
  assert.equal(live.frame(3400, 'origin', 0, 'jeffrey'), null);
  await update({ text: 'Easel change the sky' });
  assert.deepEqual(p.sent, ['aesel change the sky']);
});
