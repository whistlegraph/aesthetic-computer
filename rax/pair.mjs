// A scan starts authentication. Confirming the matching screen authorizes it.
import { accountToken, finishPairLogin, signInToPair } from './account.mjs';
import { CODE } from './pair-number.mjs';
import { guestEyeSprite } from './guest-eye.mjs';
import { paintDroneBadge } from './pair-badge.mjs';
import { glyphRows } from './handle-font.mjs';

const status = document.getElementById('say');
const number = document.getElementById('number');
const drone = document.getElementById('drone');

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
function finish(...message) {
  forget();
  drone.hidden = check.hidden = true;
  button.hidden = number.hidden = true;
  status.replaceChildren(...message);
}
// @handle in its owner's own colours, a letter each, the @ included
// (/api/handle-colors via the server); use the creation colours until then.
function coloured(handle, colors) {
  const text = '@' + handle;
  const span = document.createElement('span');
  span.className = 'ac-handle';
  if (!Array.isArray(colors) || colors.length !== text.length) {
    const at = document.createElement('span');
    at.textContent = '@';
    span.append(at, handle);
    return span;
  }
  span.append(...Array.from(text, (c, i) => {
    const letter = document.createElement('span');
    const { r, g, b } = colors[i];
    letter.style.color = `rgb(${r},${g},${b})`;
    letter.textContent = c;
    return letter;
  }));
  return span;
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

  const scan = await post('./pair/scan', { code });
  if (!scan.screen) return finish(why[scan.error] || retry);
  paintDroneBadge(drone, scan.drone, glyphRows, guestEyeSprite());
  const login = async () => {
    if (callback) return finish('Sign-in ended. Scan the screen again.');
    status.textContent = 'Opening Aesthetic Computer login…';
    if (!(await signInToPair(code, scan.drone))) {
      forget();
      location.replace('https://rax.ac/pair#' + code);
    }
  };
  const token = await accountToken();
  if (!token) return login();
  const me = await post('./pair/who', { accessToken: token });
  if (me.error === 'account') return login();
  if (!me.ok) return finish(why[me.error] || 'Couldn’t check your account. Scan the screen again.');

  const display = scan.drone && scan.screen.endsWith(' · ' + scan.drone)
    ? scan.screen.slice(0, -(' · ' + scan.drone).length) : scan.screen;
  status.replaceChildren('Pair ', coloured(me.handle, me.colors), ' with ' + display + '?');
  button.hidden = false;
  button.onclick = async () => {
    button.disabled = true;
    try {
      const result = await post('./pair', { code, accessToken: token });
      if (result.ok) finish('Paired as ', coloured(result.handle, result.colors), '.');
      else finish(why[result.error] || 'Pairing ended. Scan the screen again.');
    } catch { finish('Couldn’t reach Rax. Check your screen before scanning again.'); }
  };
}
// A phone browser may reuse this tab for a second scan of the same path.
window.addEventListener('hashchange', () => { if (location.hash) location.reload(); });
start().catch(() => {
  try { forget(); } catch {}
  drone.hidden = true;
  status.textContent = 'Pairing was interrupted. Scan the screen again.';
});
