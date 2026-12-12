import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import test from 'node:test';
import vm from 'node:vm';

const source = readFileSync(new URL('../account.mjs', import.meta.url), 'utf8')
  .replace(/^import .*;$/m, '')
  .replace('export default function mountAccount', 'function mountAccount');

function fixture({ url = 'https://oskiewar.com/', callback, native = null,
  handle = 'tester', failNative = false, userAgent = '', checkSharedSession = false, storage = new Map() } = {}) {
  const elements = new Map();
  const calls = [];
  let signed = false;
  const location = new URL(url);
  const account = { ready: false, signedIn: false, handle: '', colors: [] };
  const context = vm.createContext({
    checkSharedSession, sessionStorage: { getItem: k => storage.get(k), setItem: (k,v) => storage.set(k,v) },
    URL, console, location, navigator: { userAgent },
    dispatchEvent: event => calls.push(["change", event.detail]),
    CustomEvent: class { constructor(type, options) { this.type = type; this.detail = options.detail; } },
    history: { replaceState(_state, _title, path) { location.href = new URL(path, location).href; } },
    document: { querySelector(selector) {
      if (!elements.has(selector)) elements.set(selector, {
        hidden: true, value: '', textContent: '', handlers: {},
        classList: { toggle() {} }, focus() {}, select() {},
        addEventListener(type, handler) { this.handlers[type] = handler; },
      });
      return elements.get(selector);
    } },
    __oskiewarAccount: account,
    otpSignIn: () => ({
      session() { calls.push('otp'); if (failNative) throw new Error('storage unavailable'); return native; },
      token: async () => 'native-token',
      forget: () => calls.push('forget'),
    }),
    auth0: { createAuth0Client: async () => ({
      checkSession: async () => { calls.push('silent'); },
      handleRedirectCallback: async (value) => {
        calls.push(['callback', value]);
        const result = await callback?.();
        signed = true;
        return result;
      },
      getUser: async () => signed ? { sub: 'fixture-user' } : undefined,
      loginWithRedirect: async options => { calls.push(['redirect', options]); },
    }) },
    fetch: async url => ({ ok: true, json: async () =>
      url.includes('/handle?') ? { handle } : { colors: [] } }),
  });
  const door = vm.runInContext(source + '\nmountAccount({ checkSharedSession })', context);
  return { door, account, calls, location, context, elements };
}

test('web callback finishes before ready, overrides old OTP, and restores its room', async () => {
  let finish;
  const f = fixture({ url: 'https://oskiewar.com/?code=fixture&state=fixture',
    native: { sub: 'old-user' }, callback: () => new Promise(resolve => { finish = resolve; }) });
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(f.door.redirectPending, true);
  assert.equal(f.account.ready, false);
  finish({ appState: { returnTo: '/daffo394?map=station#play' } });
  await f.door.ready;
  assert.equal(f.account.signedIn, true);
  assert.equal(f.account.handle, '@TESTER');
  assert.equal(f.location.href, 'https://oskiewar.com/daffo394?map=station#play');
  assert.equal(f.calls.includes('otp'), false);
  assert.equal(f.calls.includes('silent'), false);
  await f.door.restore();
  assert.equal(f.calls.filter(call => call[0] === 'callback').length, 1);
});

test('callback uses captured URL even if another component changes the address', async () => {
  const original = 'https://oskiewar.com/?code=fixture&state=fixture';
  const f = fixture({ url: original });
  f.location.href = 'https://oskiewar.com/daffo394';
  await f.door.ready;
  assert.equal(f.calls.find(call => call[0] === 'callback')[1], original);
});

test('failed callback displays a retry and removes authorization parameters', async () => {
  const f = fixture({ url: 'https://oskiewar.com/?error=access_denied&state=fixture&opponent=dummy',
    callback: async () => { throw new Error('invalid state'); } });
  await f.door.ready;
  assert.equal(f.account.ready, true);
  assert.equal(f.account.signedIn, false);
  assert.equal(f.context.__oskiewarAccountOpen, true);
  assert.equal(f.elements.get('#account-panel').hidden, false);
  assert.match(f.elements.get('#account-note').textContent, /please try again/);
  assert.equal(f.elements.get('#account-go').textContent, 'log in');
  assert.equal(f.location.search, '?opponent=dummy');
});

test('a newly signed-in player without a handle gets the handle form', async () => {
  const f = fixture({ url: 'https://oskiewar.com/?code=fixture&state=fixture', handle: '' });
  await f.door.ready;
  assert.equal(f.account.signedIn, true);
  assert.equal(f.context.__oskiewarAccountOpen, true);
  assert.equal(f.elements.get('#account-title').textContent, 'pick a handle');
});

test('callback return addresses cannot navigate away from Oskiewar', async () => {
  for (const returnTo of ['https://example.com/', '//example.com/']) {
    const f = fixture({ url: 'https://oskiewar.com/?code=fixture&state=fixture',
      callback: async () => ({ appState: { returnTo } }) });
    await f.door.ready;
    assert.equal(f.location.href, 'https://oskiewar.com/');
    assert.equal(f.account.signedIn, true);
  }
});

test('normal restoration keeps the OTP session and does not handle a callback', async () => {
  const f = fixture({ native: { sub: 'native-user' } });
  await f.door.ready;
  assert.equal(f.door.redirectPending, false);
  assert.equal(f.account.handle, '@TESTER');
  assert.equal(f.calls.filter(call => typeof call === 'string').length, 1);
  assert.equal(f.calls[0], 'otp');
});

test('storage failure still settles readiness', async () => {
  const f = fixture({ failNative: true });
  await f.door.ready;
  assert.equal(f.account.ready, true);
  assert.equal(f.account.signedIn, false);
});

test('web sign-in remembers the current room and query', async () => {
  const f = fixture({ url: 'https://oskiewar.com/daffo394?map=station' });
  await f.door.ready;
  await f.elements.get('#account-redirect').handlers.click();
  const options = f.calls.find(call => call[0] === 'redirect')[1];
  assert.equal(options.appState.returnTo, '/daffo394?map=station');
  assert.equal(options.authorizationParams.redirect_uri, 'https://oskiewar.com');
});


test('the game and the login card open hosted sign-in directly, once per request', async () => {
  for (const entry of ['game', 'card']) {
    const f = fixture({ url: 'https://oskiewar.com/daffo394' });
    await f.door.ready;
    if (entry === 'game') f.context.__oskiewarAccountDoor = 'login';
    else await f.elements.get('#logout').handlers.click();
    f.context.__oskiewarAccountDoor = 'login';
    await new Promise(resolve => setImmediate(resolve));
    const redirects = f.calls.filter(call => call[0] === 'redirect');
    assert.equal(redirects.length, 1);
    assert.equal(redirects[0][1].authorizationParams.screen_hint, undefined);
    assert.equal(redirects[0][1].appState.returnTo, '/daffo394');
  }
});

test('a new tab checks AC once and carries its original room address', async () => {
  const options = { checkSharedSession: true, storage: new Map(), url: 'https://oskiewar.com/daffo394?map=station#play' };
  const first = fixture(options);
  await first.door.ready;
  const redirect = first.calls.find(call => call[0] === 'redirect')[1];
  assert.equal(redirect.authorizationParams.prompt, 'none');
  assert.equal(redirect.appState.returnTo, '/daffo394?map=station#play');
  const reload = fixture(options);
  await reload.door.ready;
  assert.ok(!reload.calls.some(call => call[0] === 'redirect'));
});

test('a quiet no-session return restores the room without opening the login panel', async () => {
  const f = fixture({ url: 'https://oskiewar.com/?error=login_required&state=fixture',
    callback: async () => { throw Object.assign(new Error('login_required'), {
      appState: { quiet: true, returnTo: '/daffo394?map=station#play' } }); } });
  await f.door.ready;
  assert.equal(f.location.href, 'https://oskiewar.com/daffo394?map=station#play');
  assert.equal(f.account.signedIn, false);
  assert.equal(f.elements.get('#account-panel').hidden, true);
});

test('the handle door still asks for a name in the field', async () => {
  const f = fixture();
  await f.door.ready;
  f.context.__oskiewarAccountDoor = 'handle';
  assert.equal(f.elements.get('#account-title').textContent, 'pick a handle');
  assert.equal(f.elements.get('#account-field').hidden, false);
  assert.equal(f.elements.get('#account-redirect').hidden, true);
});

test('the Xbox keeps the mailed-code form', async () => {
  const f = fixture({ url: 'https://oskiewar.com/daffo394',
    userAgent: 'Mozilla/5.0 (Windows NT 10.0; Win64; x64; Xbox; Xbox One) Edg/120' });
  await f.door.ready;
  f.context.__oskiewarAccountDoor = 'login';
  await new Promise(resolve => setImmediate(resolve));
  assert.ok(!f.calls.some(call => call[0] === 'redirect'));
  assert.equal(f.elements.get('#account-panel').hidden, false);
  assert.equal(f.elements.get('#account-label').textContent, 'your email');
  assert.equal(f.elements.get('#account-field').hidden, false);
});

test('sign-in from the title returns home even with a legacy room address', async () => {
  const f = fixture({ url: 'https://oskiewar.com/daffo394' });
  f.context.__oskiewarTouch = { screen: 'title' };
  await f.door.ready;
  await f.elements.get('#account-redirect').handlers.click();
  const options = f.calls.find(call => call[0] === 'redirect')[1];
  assert.equal(options.appState.returnTo, '/');
});


test('clearing a deleted account immediately drops identity and announces sign-out', async () => {
  const f = fixture({ native: { sub: 'native-user' } });
  await f.door.ready;
  f.door.clearSession();
  assert.equal(f.account.signedIn, false);
  assert.equal(f.account.handle, '');
  assert.equal(f.calls.includes('forget'), true);
  assert.equal(f.calls.at(-1)[1].signedIn, false);
});
