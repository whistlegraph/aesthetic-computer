import assert from 'node:assert/strict';
import test from 'node:test';
import { setImmediate as turn } from 'node:timers/promises';
import { deviceAuthorization } from '../pair-device.mjs';
import { createPairing } from '../pairing.mjs';

const url = 'https://hi.aesthetic.computer/activate?user_code=ABCD-EFGH';
const response = (json, status = 200) => Response.json(json, { status });
const grant = { verification_uri_complete: url, user_code: 'ABCD-EFGH', device_code: 'private-grant', expires_in: 900, interval: 5 };

test('the server polls at the issued interval and backs off on slow_down', async () => {
  const delays = [];
  const replies = [response(grant), response({ error: 'authorization_pending' }, 403),
    response({ error: 'slow_down' }, 429), response({ access_token: 'verified-on-server' })];
  const device = await deviceAuthorization('rax-client', async (address, opts) => {
    assert.equal(new URL(address).origin, 'https://hi.aesthetic.computer');
    assert.equal(opts.body.get('client_id'), 'rax-client');
    if (address.endsWith('/token')) assert.equal(opts.body.get('device_code'), grant.device_code);
    else assert.equal(opts.body.get('scope'), 'openid');
    return replies.shift();
  }, async delay => delays.push(delay))(new AbortController().signal);
  assert.equal(device.url, url);
  assert.equal(device.userCode, grant.user_code);
  assert.equal(await device.token(), 'verified-on-server');
  assert.deepEqual(delays, [5000, 5000, 10000]);
});

test('foreign activation URLs and denied grants cannot release a token', async () => {
  const signal = new AbortController().signal;
  await assert.rejects(deviceAuthorization('rax', async () =>
    response({ ...grant, verification_uri_complete: 'https://example.org/activate' }))(signal));
  const device = await deviceAuthorization('rax', async path => path.endsWith('/token')
    ? response({ error: 'access_denied' }, 403) : response(grant), async () => {})(signal);
  await assert.rejects(device.token());
});

for (const disconnect of [false, true]) {
  test(disconnect ? 'closing the screen invalidates an in-flight authorization' : 'two scans share one grant and one screen approval', async () => {
    let release, grantSignal, starts = 0;
    const shown = [], seated = [], ws = {};
    const pairing = createPairing({
      verify: async token => token === 'test-token' && { handle: 'jo' },
      authorizeDevice: async signal => {
        starts++;
        grantSignal = signal;
        return { url, userCode: grant.user_code, token: () => new Promise(resolve => { release = resolve; }) };
      },
      showDeviceCode: (_, data) => shown.push(data),
    });
    const approve = account => { seated.push(account.handle); return true; };
    const { code, address } = await pairing.create(ws, 'screen', approve);
    const results = await Promise.all([pairing.device(code, 'phone'), pairing.device(code, 'phone')]);
    assert.deepEqual(results, Array(2).fill({ status: 200, url }));
    assert.deepEqual(await pairing.locate(address, null, 'phone'), { status: 200, url: 'https://hi.aesthetic.computer/activate' });
    assert.equal(starts, 1);
    assert.equal(shown.length, 1);
    assert.deepEqual(Object.keys(shown[0]).sort(), ['address', 'code', 'number', 'ttl', 'userCode']);
    assert.ok(shown[0].ttl > 170000 && shown[0].ttl <= 180000, 'a scanned code lives three minutes from the scan');
    assert.equal((await pairing.create(ws, 'screen', approve)).userCode, grant.user_code);
    assert.deepEqual(seated, []);
    if (disconnect) pairing.drop(ws);
    release('test-token');
    await turn();
    assert.ok(grantSignal.aborted);
    assert.deepEqual(seated, disconnect ? [] : ['jo']);
    assert.equal((await pairing.device(code, 'phone')).status, 410);
  });
}
