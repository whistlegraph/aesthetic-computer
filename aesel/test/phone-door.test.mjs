import test from 'node:test';
import assert from 'node:assert/strict';
import {requireAccountEntry} from '../src/account-entry.mjs';

// A session with no browser: signed out until the phone finishes.
function phoneSession({finish, fail} = {}) {
  const session = {device: true, handle: null, signedIn: false, calls: 0,
    async requireAccount() { if (!this.signedIn) throw Object.assign(new Error('sign in'), {code: 'signed-out'}); },
    async loginDevice({onCode, signal}) {
      this.calls++;
      onCode({url: 'https://hi.example/activate?user_code=ABCD-EFGH', code: 'ABCD-EFGH', page: 'https://hi.example/activate'});
      await new Promise((resolve, reject) => { finish?.(resolve); fail?.(reject); signal?.addEventListener('abort', () => reject(new Error('sign-in cancelled'))); });
      this.signedIn = true; this.handle = 'jeffrey';
      return 'jeffrey';
    },
    async login() { assert.fail('the browser was asked'); }};
  return session;
}

test('with no browser the code is on the door as it opens, and a scan walks through', async () => {
  let written = '', scanned;
  const session = phoneSession({finish: resolve => { scanned = resolve; }});
  const asked = [];
  const entry = requireAccountEntry(session, {output: {write(s) { written += s; }}, env: {AESEL_GREETED: '1'},
    question: prompt => { asked.push(prompt); setTimeout(scanned, 5); return new Promise(() => {}); }});
  assert.equal(await entry, true);
  assert.match(written, /Scan with your phone to sign in/);
  assert.match(written, /hi\.example\/activate and enter ABCD-EFGH/);
  assert.doesNotMatch(written, /Enter sign in/);
  assert.equal(session.calls, 1);
  assert.equal(asked.length, 1);
});

test('q leaves the door and stops the waiting sign-in; Enter only keeps waiting', async () => {
  const session = phoneSession();
  const answers = ['', 'q'];
  assert.equal(await requireAccountEntry(session, {output: {write() {}}, env: {AESEL_GREETED: '1'}, question: async () => answers.shift()}), false);
  assert.equal(session.calls, 1);
});

test('a sign-in that fails puts Enter back on the door', async () => {
  let written = '', refuse;
  const session = phoneSession({fail: reject => { refuse = reject; }});
  let asks = 0;
  const entry = requireAccountEntry(session, {output: {write(s) { written += s; }}, env: {AESEL_GREETED: '1'},
    question: () => { if (++asks === 1) { setTimeout(() => refuse(new Error('sign-in timed out')), 5); return new Promise(() => {}); } return Promise.resolve('q'); }});
  assert.equal(await entry, false);
  assert.match(written, /sign-in timed out/);
  assert.match(written, /Enter sign in with your phone/);
});
