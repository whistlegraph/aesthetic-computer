// 📱 The phone's side of a pairing (pairing.mjs). A screen showed a QR; this
// page reads the code from the address's fragment, shows the number that
// screen shows, and on a tap (never before) sends the code with this phone's
// own AC token to the rax server, which signs that one screen in.
import { accountToken, signInToPair } from './account.mjs';
import { pairNumber, CODE } from './pair-number.mjs';

const $ = (id) => document.getElementById(id);
const say = (text) => ($('say').textContent = text);
const show = (...ids) => {
  for (const id of ['number', 'note', 'yes', 'in', 'no']) $(id).hidden = !ids.includes(id);
};

// The code leaves the address bar (and the history) at once; a reload of
// this tab still has it, another tab never does.
let code = location.hash.slice(1);
try {
  if (CODE.test(code)) sessionStorage.setItem('rax-pair', code);
  else code = sessionStorage.getItem('rax-pair') || '';
  history.replaceState(null, '', location.pathname);
} catch {}

const post = async (path, body) => {
  try {
    const r = await fetch(new URL(path, import.meta.url), {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body),
      referrerPolicy: 'no-referrer',
      cache: 'no-store',
    });
    return await r.json();
  } catch {
    return null;
  }
};

const WHY = {
  gone: 'That code was used or ran out. Scan the screen again.',
  slow: 'Too many tries. Wait a minute, then scan again.',
  account: 'This phone’s sign-in was not accepted. Sign in again, then scan again.',
  handle: 'This account has no @handle yet. Make one at aesthetic.computer, then scan again.',
};

let busy = false;
async function start() {
  if (busy) return;
  busy = true;
  try {
    if (!CODE.test(code)) return void (show(), say('Nothing to sign in. Scan the code on the screen running rax.'));
    const number = await pairNumber(code);
    void number; // (the screen no longer shows it, so the phone does not ask for it to be checked)
    show();
    // 🔑 (No sign-in kept on this phone at all: straight to hi.aesthetic.computer, without waiting on a token that is not there.)
    let kept = true;
    try { kept = Object.keys(localStorage).some((k) => k.startsWith('@@auth0spajs@@')); } catch {}
    if (!kept) { try { sessionStorage.setItem('rax-pair-signed', '1'); } catch {} if (await signInToPair(code)) return; }
    const token = await accountToken();
    // 🔑 Not signed in on this phone: straight to hi.aesthetic.computer (sign in, or make an account), and back here, where the screen is signed in at once (2026-11-30, @jeffrey). Off rax.ac (an older code's address) the way is a link to rax.ac's page.
    if (!token) {
      try { sessionStorage.setItem('rax-pair-signed', '1'); } catch {}
      say('taking you to sign in…');
      if (await signInToPair(code)) return;
      $('in').href = `https://rax.ac/pair#${code}`;
      return void (show('in'), say('Sign in on this phone to sign in the screen.'));
    }
    // Whose token this is, as the rax server will see it.
    try { sessionStorage.removeItem('rax-pair-signed'); } catch {}
    const me = await post('./pair/who', { accessToken: token }), handle = me?.handle;
    if (!me?.ok) return void (show(...(me?.error === 'account' ? ['in'] : [])), say(WHY[me?.error] || 'The rax server did not answer. Try again in a moment.'));
    const approve = async () => {
      $('yes').disabled = true;
      const answer = await post('./pair', { code, accessToken: token });
      forget();
      show();
      say(answer?.ok ? `You're in as @${answer.handle}. Continue in rax! You can close this tab.` : WHY[answer?.error] || 'That did not go through. Scan the screen again.');
    };
    $('yes').onclick = approve;
    // (Signed in already, or back from signing in: scanning the screen was the asking. The screen is signed in at once and the page says so. 2026-11-30, @jeffrey: "if we already have an ac login just flip it to the success page … and let us play".)
    return void approve();
  } finally {
    busy = false;
  }
}
function forget() {
  code = '';
  try { sessionStorage.removeItem('rax-pair'); } catch {}
}
$('no').onclick = () => { forget(); show(); say('Cancelled. Nothing was signed in.'); };
// Back from signing in (it opens beside this page): look again.
document.addEventListener('visibilitychange', () => { if (!document.hidden && !$('in').hidden) void start(); });
void start();
