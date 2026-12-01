// The device grant belongs to the server. Only the verification URL goes to
// the phone, and only the user code goes to the waiting game socket.
import { setTimeout as delay } from 'node:timers/promises';

const origin = 'https://hi.aesthetic.computer';

export function deviceAuthorization(clientId, request = fetch, wait = delay) {
  async function post(path, fields, signal) {
    const response = await request(origin + path, {
      method: 'POST',
      body: new URLSearchParams({ client_id: clientId, ...fields }),
      redirect: 'error',
      signal: AbortSignal.any([signal, AbortSignal.timeout(8000)]),
    });
    const data = await response.json();
    if (!response.ok && !data.error) throw Error('Device authorization unavailable');
    return data;
  }
  return async (signal) => {
    const grant = await post('/oauth/device/code', { scope: 'openid' }, signal);
    const url = new URL(grant.verification_uri_complete);
    if (url.origin !== origin || url.pathname !== '/activate' || url.username || url.password ||
        url.searchParams.get('user_code') !== grant.user_code || typeof grant.device_code !== 'string' || !grant.device_code ||
        !/^[A-Z0-9]{4}-?[A-Z0-9]{4}$/.test(grant.user_code) ||
        !(grant.expires_in > 0)) throw Error('Invalid device grant');
    return {
      url: url.href,
      userCode: grant.user_code,
      async token() {
        const lifetime = AbortSignal.any([signal, AbortSignal.timeout(Math.min(grant.expires_in, 900) * 1000)]);
        let interval = Math.max(1, Number(grant.interval) || 5) * 1000;
        while (!lifetime.aborted) {
          await wait(interval, undefined, { signal: lifetime });
          const result = await post('/oauth/token', {
            grant_type: 'urn:ietf:params:oauth:grant-type:device_code',
            device_code: grant.device_code,
          }, lifetime);
          if (result.access_token) return result.access_token;
          if (result.error === 'slow_down') interval += 5000;
          else if (result.error !== 'authorization_pending') break;
        }
        throw Error('Device authorization ended');
      },
    };
  };
}
