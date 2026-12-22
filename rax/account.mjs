import { secondPlayer } from './pair-desk.mjs';
// Reuse the existing AC browser session. On aesthetic.computer there is no
// sign-in UI or token persistence here; rax.ac signs in on its own (below).
const CLIENT_ID = 'LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt';
// Under the prompt's paper the host page is the same origin and already holds
// the session: its token is this world's token, with no second sign-in.
export function sameOriginHost() {
  try {
    return window.parent !== window && window.parent.location.origin === location.origin ? window.parent : null;
  } catch {
    return null;
  }
}
const stored = () => {
  try {
    return Object.keys(localStorage).some((k) => k.startsWith(`@@auth0spajs@@::${CLIENT_ID}`));
  } catch {
    return false;
  }
};
// 🪪 A session handed to AC's pages by a host (the native app's shared login, the desktop app, the VS Code extension) is kept by boot.mjs as `session-aesthetic`, on this same origin: base64 JSON of { accessToken, account }. rax opened on its own (a page loaded again at /rax/, with no prompt around it) reads it there, so it comes up as who the prompt was, not as a guest (2026-11-20). An expired one is refused by the server and the visit is a guest's, as before.
const handed = () => {
  try {
    const kept = localStorage.getItem('session-aesthetic');
    return (kept && JSON.parse(atob(decodeURIComponent(kept)))?.accessToken) || null;
  } catch {
    return null;
  }
};
// Known at once, before any network: is someone signed in here? The server
// holds the seat for the handle when this says yes, so a slow sign-in never
// shows as a guest first.
export function accountExpected() {
  if (secondPlayer) return false; // Player two signs in through their own on-screen pairing code.
  const h = sameOriginHost();
  return !!(window.acTOKEN || h?.acTOKEN || h?.acUSER || stored() || handed() || returning());
}
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
// 🏠 rax.ac is rax on a name of its own (2026-11-27). aesthetic.computer's
// session lives in that origin's storage, so here rax keeps its own: the same
// Auth0 app, signed into from this page and kept in rax.ac's storage.
const OWN = location.hostname === 'rax.ac';
let auth0;
async function client() {
  if (!auth0) {
    await import('./auth0.js');
    auth0 ||= new window.auth0.Auth0Client({
      domain: 'https://hi.aesthetic.computer',
      clientId: CLIENT_ID,
      cacheLocation: 'localstorage',
      useRefreshTokens: true,
      authorizationParams: { redirect_uri: location.origin },
      httpTimeoutInSeconds: 15,
    });
  }
  return auth0;
}
// Back from Auth0 (?code=…&state=…): finish once and take the code out of the
// address. Nothing about place is carried: rax is one world, and the page
// comes up where this browser last stood, as on any load (client.mjs).
const returning = () => OWN && /[?&]code=/.test(location.search) && /[?&]state=/.test(location.search);
let landed, requestedHandle = false;
export function takeHandleRequest() {
  const asked = requestedHandle;
  requestedHandle = false;
  return asked;
}
const land = () =>
  (landed ||= (async () => {
    if (!returning()) return;
    try {
      const back = await (await client()).handleRedirectCallback();
      requestedHandle = back?.appState?.getHandle === true;
      // 📱 Signed in from a phone's pair page (pair.mjs signInToPair): back to that page, which signs the screen in.
      if (back?.appState?.pair && location.pathname !== '/pair') { location.replace(`/pair#${back.appState.pair}`); await new Promise(() => {}); }
    } catch {}
    try {
      const address = new URL(location.href);
      for (const k of ['code', 'state', 'error', 'error_description']) address.searchParams.delete(k);
      history.replaceState(history.state, '', address);
    } catch {}
  })());
export async function accountToken() {
  if (secondPlayer) return null; // Player two signs in through their own on-screen pairing code.
  await land();
  try {
    if (window.acTOKEN) return window.acTOKEN;
    const h = sameOriginHost();
    if (h) {
      // The host may still be starting its own session: give it a moment
      // (8 s: on a slow link the prompt's own sign-in takes that long)
      // rather than opening a second one beside it.
      for (let i = 0; i < 80 && !h.acTOKEN && !h.auth0Client && stored(); i++) await sleep(100);
      if (h.acTOKEN) return h.acTOKEN;
      if (h.auth0Client) {
        try {
          const token = await h.auth0Client.getTokenSilently();
          if (token) return token;
        } catch {}
      }
    }
    if (window.auth0Client) return await window.auth0Client.getTokenSilently();
    if (location.hostname !== 'aesthetic.computer' && !OWN) return null;
    if (!h && !stored() && handed()) return handed(); // (standing alone, with a host's session and none of its own)
    if (!stored()) return null;
    return await (await client()).getTokenSilently({ timeoutInSeconds: 15 });
  } catch {
    return null;
  }
}
// 🪪 The way to a seat. Under the prompt the host's own sign-up opens; a
// page on its own goes to the prompt, where an account or a handle is made.
// 📱 A phone on rax.ac's pair page with no sign-in goes straight to hi.aesthetic.computer (sign in, or make an account), and comes back to the page with its code (land, above).
export async function signInToPair(code) {
  if (!OWN) return false;
  sessionStorage.setItem('rax-pair-login', '1');
  await (await client()).loginWithRedirect({ appState: { pair: code }, authorizationParams: { 'ext-rax': 'pair' } });
  return true;
}
// Only a checked SDK transaction can resume this tab's scanned code.
export async function finishPairLogin(code) {
  const back = await (await client()).handleRedirectCallback();
  if (!code || back?.appState?.pair !== code) throw Error('Pair transaction mismatch');
}
export function warmSignIn() {
  if (document.querySelector('link[data-rax-sign-in]')) return;
  const link = document.createElement('link');
  link.rel = 'preconnect';
  link.href = 'https://hi.aesthetic.computer';
  link.dataset.raxSignIn = '';
  document.head.append(link);
  if (OWN && !secondPlayer) void import('./auth0.js').catch(() => {});
}

export function askAccount(needs = 'account', mode = 'signup', getHandle = false) {
  if (secondPlayer) return; // Player two signs in through their own on-screen pairing code.
  const h = sameOriginHost();
  if (needs === 'account' && typeof h?.acLOGIN === 'function') return void h.acLOGIN(mode);
  // On rax.ac the sign-in is this page's own.
  if (needs === 'account' && OWN) {
    try {
      if (location.pathname === '/prompt' || location.pathname === '/~nopaint')
        sessionStorage.setItem(BACK, location.pathname + location.search + location.hash);
      else sessionStorage.removeItem(BACK); // A previous prompt login may have been cancelled.
    } catch {}
    return client().then((auth) => auth.loginWithRedirect(mode === 'signup' ? {
      authorizationParams: { screen_hint: 'signup' }, ...(getHandle && {appState:{getHandle:true}}),
    } : {}));
  }
  const to = needs === 'account' ? (mode === 'login' ? 'https://aesthetic.computer/hi' : 'https://aesthetic.computer/?signup') : 'https://aesthetic.computer/prompt~handle%20';
  try {
    (window.top || window).location.href = to;
  } catch {
    location.href = to;
  }
}

// Only the top-level Rax page owns this login. Reply on the requesting
// document's port so a navigation cannot deliver a token to its successor.
export async function promptAccount(action, port, subject) {
  if (location.origin !== 'https://rax.ac' || window !== top || secondPlayer || window.raxSteam) return;
  let reply = null;
  try {
    if (action === 'login' || action === 'signup') return await askAccount('account', action);
    if (action === 'logout') {
      const auth = await client();
      try { localStorage.removeItem('session-aesthetic'); } catch {}
      return await auth.logout({ logoutParams: { returnTo: location.origin } });
    }
    if (action !== 'session' || !accountExpected()) return;
    const token = await accountToken();
    if (!token) return;
    const user = window.acTOKEN ? window.acUSER : await (window.auth0Client || auth0)?.getUser();
    if (typeof user?.sub !== 'string' || !user.sub) return;
    // The prompt only needs the subject for its normal handle lookup. Fetch
    // a fresh access token on demand, and never switch accounts under it.
    if (subject === undefined) reply = { sub: user.sub, email_verified: user.email_verified };
    else if (subject === user.sub) reply = token;
  } catch {
    if (action !== 'session') console.warn('Rax sign-in is unavailable.');
  } finally {
    if (port) { port.postMessage(reply); port.close(); }
  }
}

// 📱 (Back from Auth0 with a pair page to return to: go there at once, before the world is loaded behind it.)
const pairPage = location.pathname.endsWith('/pair');
const pairCallbackAtRoot = () => {
  try {
    return OWN && location.pathname === '/' && (returning() || answered()) && sessionStorage.getItem('rax-pair') &&
      (sessionStorage.getItem('rax-pair-login') || sessionStorage.getItem('rax-pair-signed'));
  }
  catch { return false; }
};

// 🔁 One sign-in for both names (2026-12-01, @jeffrey): rax.ac with no session
// of its own asks hi.aesthetic.computer, without showing it, whether this
// browser is signed in there (prompt=none). A top-level bounce, not Auth0's
// hidden frame, so Safari's cookie rules let it through. Once a tab; the
// address is kept and put back. Signed in there: back with a code (land,
// above). Not: back with login_required, and the visit is a guest's as before.
// 📣 Not asked of a visitor who cannot be signed in there: one who followed a labelled link (an ad: utm_source), or
// whose page is inside another app's own browser (Instagram, Facebook, TikTok, Snapchat), which keeps cookies of its
// own. For them the question was only a second load of the whole game before the first frame (2026-12-19). They can
// still sign in from "Get a handle".
const arrivesNew = () => /[?&]utm_source=/.test(location.search) ||
  /\b(FBAN|FBAV|FB_IAB|Instagram|Barcelona|musical_ly|BytedanceWebview|TikTok|Snapchat)\b/.test(navigator.userAgent || '');
const ASKED = 'rax-asked-hi';
const BACK = 'rax-asked-hi-back';
const answered = () => OWN && /[?&]error=/.test(location.search) && /[?&]state=/.test(location.search);
function putBack() {
  try {
    const back = sessionStorage.getItem(BACK);
    sessionStorage.removeItem(BACK);
    const address = new URL(back || location.href, location.origin);
    if (!back) for (const k of ['code', 'state', 'error', 'error_description']) address.searchParams.delete(k);
    if (address.href !== location.href) history.replaceState(history.state, '', address);
  } catch {}
}
// index.html forwards the registered root callback before the game uses it.
if (pairCallbackAtRoot()) await new Promise(() => {});
if (!pairPage) {
  if (answered()) putBack();
  else if (returning()) await land().then(putBack);
  // The Steam session pairs by phone. Browser SSO would wait forever
  // for a navigation the launcher deliberately refuses.
  else if (OWN && !window.raxSteam && window.top === window && !navigator.webdriver && !stored() && !handed() && !arrivesNew()) {
    let asked = true;
    try { asked = !!sessionStorage.getItem(ASKED); sessionStorage.setItem(ASKED, '1'); } catch {}
    if (!asked) {
      try {
        sessionStorage.setItem(BACK, location.pathname + location.search + location.hash);
        await (await client()).loginWithRedirect({ authorizationParams: { prompt: 'none' } });
        await new Promise(() => {}); // (the page is leaving: nothing below runs as a guest first)
      } catch {}
    }
  }
}
