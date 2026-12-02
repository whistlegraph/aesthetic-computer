// A scan starts authentication. Confirming the matching screen authorizes it.
import { accountToken, finishPairLogin, signInToPair } from './account.mjs';
import { CODE, pairNumber } from './pair-number.mjs';

const status = document.getElementById('say');
const number = document.getElementById('number');
const button = document.getElementById('pair');
const check = document.getElementById('check');
const retry = 'Open the current address on your Rax screen or scan its QR.';
const why = {
  gone: 'This code expired or was used. ' + retry,
  slow: 'Too many tries. Wait a minute, then scan again.',
  handle: 'Create a handle at aesthetic.computer, then scan the screen again.',
};
async function post(path, body) {
  const response = await fetch(new URL(path, import.meta.url), {
    method: 'POST', headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify(body), referrerPolicy: 'no-referrer', cache: 'no-store',
    redirect: 'error', signal: AbortSignal.timeout(15000),
  });
  return response.json();
}
function forget() {
  sessionStorage.removeItem('rax-pair');
  sessionStorage.removeItem('rax-pair-login');
  sessionStorage.removeItem('rax-pair-signed');
}
function finish(message) {
  forget();
  check.hidden = true;
  button.hidden = number.hidden = true;
  status.textContent = message;
}
async function start() {
  const query = new URLSearchParams(location.search);
  const callback = ['code', 'error', 'state'].some(key => query.has(key));
  const fragment = location.hash.slice(1);
  let code;
  if (callback) {
    code = sessionStorage.getItem('rax-pair');
    try { await finishPairLogin(code); }
    finally {
      forget();
      history.replaceState(null, '', location.pathname);
    }
  } else {
    history.replaceState(null, '', location.pathname);
    code = fragment || sessionStorage.getItem('rax-pair');
  }
  if (!callback && /^\d{4}$/.test(code || '')) {
    const address = code;
    const locate = value => post('./pair/locate', { address, check: value });
    let result = await locate();
    if (result.url) {
      const url = new URL(result.url);
      if (url.origin !== 'https://hi.aesthetic.computer' || url.pathname !== '/activate') throw Error('Invalid activation URL');
      forget();
      location.replace(url.href);
      return;
    }
    if (!result.check) return finish(why[result.error] || retry);
    status.textContent = 'Confirm this screen to continue to login.';
    const input = check.querySelector('input');
    check.hidden = button.hidden = false;
    button.textContent = 'Continue';
    input.focus();
    for (;;) {
      await new Promise(resolve => {
        button.onclick = () => { if (/^\d{4}$/.test(input.value)) resolve(); };
        input.onkeydown = e => { if (e.key === 'Enter') button.click(); };
      });
      button.disabled = true;
      result = await locate(input.value);
      button.disabled = false;
      if (result.error !== 'check') break;
      status.textContent = 'Read the confirmation code from your Rax screen.';
      input.select();
    }
    check.hidden = button.hidden = true;
    button.textContent = 'Pair this screen';
    if (!result.code) return finish(why[result.error] || retry);
    code = result.code;
  }
  if (!code || !CODE.test(code)) return finish(retry);
  sessionStorage.setItem('rax-pair', code);

  if (!callback) {
    const device = await post('./pair/device', { code });
    if (device.url) {
      const url = new URL(device.url);
      if (url.origin !== 'https://hi.aesthetic.computer') throw Error('Invalid activation URL');
      forget();
      location.replace(url.href);
      return;
    }
    if (device.mode !== 'browser') return finish(why[device.error] || 'Pairing is unavailable. Scan the screen again.');
  }

  const login = async () => {
    if (callback) return finish('Sign-in ended. Scan the screen again.');
    status.textContent = 'Opening Aesthetic Computer login…';
    if (!(await signInToPair(code))) {
      forget();
      location.replace('https://rax.ac/pair#' + code);
    }
  };
  const token = await accountToken();
  if (!token) return login();
  const me = await post('./pair/who', { accessToken: token });
  if (me.error === 'account') return login();
  if (!me.ok) return finish(why[me.error] || 'Couldn’t check your account. Scan the screen again.');

  number.textContent = await pairNumber(code);
  status.textContent = 'Pair as @' + me.handle + ' if this number matches your Rax screen.';
  number.hidden = button.hidden = false;
  button.onclick = async () => {
    button.disabled = true;
    try {
      const result = await post('./pair', { code, accessToken: token });
      finish(result.ok ? 'Paired as @' + result.handle + '. You can play on your screen.' :
        why[result.error] || 'Pairing ended. Scan the screen again.');
    } catch { finish('Couldn’t reach Rax. Check your screen before scanning again.'); }
  };
}
// A phone browser may reuse this tab for a second scan of the same path.
window.addEventListener('hashchange', () => { if (location.hash) location.reload(); });
start().catch(() => {
  try { forget(); } catch {}
  status.textContent = 'Pairing was interrupted. Scan the screen again.';
});
