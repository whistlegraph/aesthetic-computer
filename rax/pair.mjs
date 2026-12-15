// A scan starts authentication. Confirming the matching screen authorizes it.
import { accountToken, finishPairLogin, signInToPair } from './account.mjs';
import { CODE } from './pair-number.mjs';
import { guestEyeSprite } from './guest-eye.mjs';
import { paintDroneBadge, paintPairLabel } from './pair-badge.mjs';
import { glyphRows } from './handle-font.mjs';

const status = document.getElementById('say');
const number = document.getElementById('number');
const drone = document.getElementById('drone');

const button = document.getElementById('pair');
const action = button.querySelector('span');
const check = document.getElementById('check');
const retry = 'Scan the QR code again.';
function problem(reason, next = retry) {
  const step = document.createElement('span');
  step.className = 'next';
  step.textContent = next;
  finish(reason, step);
}
function explain(error, fallback) {
  if (error === 'gone') return problem('This code expired or was used.');
  if (error === 'slow') return problem('Too many tries.', 'Wait a minute before scanning again.');
  if (error === 'handle') {
    const link = document.createElement('a');
    link.href = 'https://aesthetic.computer/imnew';
    link.textContent = 'Create a handle';
    return problem(link, 'Then scan the QR code again.');
  }
  if (fallback) return problem(fallback);
  finish('Scan the QR code or open the address on your screen.');
}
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
  try { forget(); } catch {}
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
    if (!result.check) return explain(result.error);
    status.textContent = '';
    const input = check.querySelector('input');
    check.hidden = button.hidden = false;
    action.textContent = 'Continue';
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
      status.textContent = 'Check the code and try again.';
      input.select();
    }
    check.hidden = button.hidden = true;
    action.textContent = 'Pair';
    if (!result.code) return explain(result.error);
    code = result.code;
  }
  if (!code || !CODE.test(code)) return explain();
  sessionStorage.setItem('rax-pair', code);

  const scan = await post('./pair/scan', { code });
  if (!scan.screen) return explain(scan.error);
  const login = async () => {
    if (callback) return problem('Sign-in ended.');
    status.textContent = 'Opening sign-in…';
    if (!(await signInToPair(code))) {
      forget();
      location.replace('https://rax.ac/pair#' + code);
    }
  };
  const token = await accountToken();
  if (!token) return login();
  const me = await post('./pair/who', { accessToken: token });
  if (me.error === 'account') return login();
  if (!me.ok) return explain(me.error, 'Couldn’t check your account.');

  paintDroneBadge(drone, scan.drone, glyphRows, guestEyeSprite());
  const display = scan.drone && scan.screen.endsWith(' · ' + scan.drone)
    ? scan.screen.slice(0, -(' · ' + scan.drone).length) : scan.screen;
  const target = document.createElement('span');
  target.className = 'target';
  const arrow = document.createElement('span');
  arrow.className = 'pair-arrow';
  arrow.setAttribute('role', 'img');
  arrow.setAttribute('aria-label', 'with');
  arrow.textContent = '↔';
  target.append(arrow, ' ');
  if (/^ff1$/i.test(display)) {
    const computer = document.createElement('span');
    computer.className = 'ff1';
    computer.textContent = 'FF1 Art Computer';
    target.append(computer);
  } else {
    target.append(/^rax(?:[.]ac)?(?: screen)?$/i.test(display)
      ? document.querySelector('h1 .rax-mark').cloneNode(true) : display);
  }
  const label = document.createElement('canvas');
  label.textContent = drone.hidden ? 'Pair' : 'Pair with';
  label.setAttribute('aria-hidden', 'true');
  button.setAttribute('aria-label', drone.hidden ? 'Pair' : 'Pair with ' + scan.drone);
  action.replaceChildren(label);
  paintPairLabel(label, label.textContent, glyphRows);
  status.replaceChildren(coloured(me.handle, me.colors), ' ', target);
  button.hidden = false;
  button.onclick = async () => {
    button.disabled = true;
    try {
      const result = await post('./pair', { code, accessToken: token });
      if (result.ok) finish('Paired as ', coloured(result.handle, result.colors));
      else explain(result.error, 'Pairing ended.');
    } catch { problem('Connection lost.', 'Check your screen before scanning again.'); }
  };
}
// A phone browser may reuse this tab for a second scan of the same path.
window.addEventListener('hashchange', () => { if (location.hash) location.reload(); });
start().catch(() => problem('Pairing was interrupted.'));
