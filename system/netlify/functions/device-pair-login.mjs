// device-pair-login.mjs — On-device browser login for AC identity switching.
// Opened by the native OS: /api/device-pair-login?code=XXXXXX
// Handles Auth0 login flow, then claims the device-pair code with user's
// handle, AC token, and device tokens (Claude + GitHub).

export async function handler(event) {
  const params = new URLSearchParams(event.rawQuery || event.rawQueryString ||
    event.queryStringParameters || String(event.rawUrl || "").split("?")[1] || "");
  const requestedCode = params.get("code") || "";
  const code = /^[A-Z0-9]{6}$/i.test(requestedCode) ? requestedCode.toUpperCase() : "";

  const html = `<!DOCTYPE html>
<html lang="en"><head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>Sign in · Aesthetic.Computer</title>
<meta name="theme-color" content="#50465a">
<link rel="stylesheet" href="/auth0/page.css">
<style>
/* The shared card (auth0/page.css) carries the look. These are this page's
   own hooks: the script sets #status's class to err, ok or nothing. */
@font-face{font-family:Berkeley;src:url('/type/webfonts/BerkeleyMonoVariable-Regular.woff2') format('woff2');font-display:swap}
.ac-card{font:16px/1.45 Berkeley,Menlo,monospace}
.ac-card .identity{display:block;margin:0 0 12px;font-size:21px;color:var(--font-default-color);text-decoration:none}
.ac-card h1{font-family:Processing,monospace;font-weight:400}
.ac-card button{font-weight:400}
#status{min-height:1.45em;margin:20px 0 0;font-weight:600;overflow-wrap:anywhere}
#status:empty{display:none}
#status .step{display:block;margin-top:8px;font-weight:400;color:var(--font-default-color)}
#status a.step{color:var(--link-color)}
#status.err{color:#b3261e}
#status.ok{color:#1f6f2a}
#otp{letter-spacing:.22em;font-size:1.3rem;text-align:center}
#email-destination{overflow-wrap:anywhere}
</style>
</head><body class="ac-page">
<main class="ac-card" aria-labelledby="title">
  <a class="identity" href="https://aesthetic.computer">Aesthetic<span class="ac-dot">.</span>Computer</a>
  <h1 id="title">Sign in</h1>
  <div class="code ac-code" aria-label="Device pairing code">${code || "------"}</div>
  <form id="email-form">
    <label for="email">Email</label>
    <input id="email" name="email" type="email" autocomplete="email" autocapitalize="none" spellcheck="false" required>
    <button class="btn" id="login-btn" type="submit">Send email code →</button>
  </form>
  <form id="code-form" hidden>
    <p id="email-destination"></p>
    <label for="otp">Email code</label>
    <input id="otp" name="code" type="text" inputmode="numeric" autocomplete="one-time-code" pattern="[0-9]{6}" maxlength="6" required>
    <button class="btn" id="verify-btn" type="submit">Sign in →</button>
    <button class="btn secondary" id="change-email" type="button">Send another code</button>
  </form>
  <div id="status" role="status" aria-live="polite"></div>
  <button class="btn secondary" id="popup-btn" type="button" hidden>Open sign-in in a new window →</button>
  <button class="btn secondary" id="retry-pair" type="button" hidden>Try connecting again</button>
</main>

<script src="/aesthetic.computer/dep/auth0-spa-js.production.js"></script>
<script type="module">
import { otpSignIn } from "/aesthetic.computer/lib/auth0-otp.mjs";
let DEVICE_CODE = ${JSON.stringify(code)};
const query = new URLSearchParams(location.search);
const returning = query.has("state") && query.has("code");
try {
  if (returning) DEVICE_CODE = sessionStorage.getItem("ac-device-pair-code") || "";
  if (!/^[A-Z0-9]{6}$/.test(DEVICE_CODE)) DEVICE_CODE = "";
  if (DEVICE_CODE) sessionStorage.setItem("ac-device-pair-code", DEVICE_CODE);
} catch (_) {}
const el = id => document.getElementById(id);
document.querySelector(".code").textContent = DEVICE_CODE || "------";
const CLIENT_ID = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt";
const otp = otpSignIn({clientId:CLIENT_ID,redirectUri:window.location.origin});
let auth0Client = null, email = "", busy = false, paired = false, claimToken = "";
const theme = window.matchMedia?.("(prefers-color-scheme: light)");
function applyTheme() { document.body.classList.toggle("light-mode", !!theme?.matches); }
applyTheme();theme?.addEventListener?.("change",applyTheme);
function status(message, error = false) {
  el("status").textContent = message;
  el("status").className = error ? "err" : "";
}
function step(text, href) {
  const node = document.createElement(href ? "a" : "span");
  node.className = "step";
  node.textContent = text;
  if (href) node.href = href;
  return node;
}
async function colorHandle(node, handle) {
  const name = String(handle).replace(/^@/, "");
  const at = document.createElement("span");
  at.textContent = "@";
  node.replaceChildren(at, name);
  if (!/^[a-z0-9_-]{1,64}$/i.test(name)) return;
  try {
    const response = await fetch("/api/oskiewar-leaderboard?handles=" + encodeURIComponent(name.toLowerCase()));
    if (!response.ok) return;
    const standings = await response.json();
    const colors = standings.players?.find(player => player.handle === name.toLowerCase())?.colors;
    const characters = [...("@" + name)];
    if (!Array.isArray(colors) || colors.length !== characters.length ||
        !colors.every(c => c && [c.r,c.g,c.b].every(v => Number.isFinite(v) && v >= 0 && v <= 255))) return;
    const letters = characters.map((character, index) => {
      const letter = document.createElement("span"), c = colors[index];
      letter.textContent = character;
      letter.style.color = "rgb(" + [c.r,c.g,c.b].join(",") + ")";
      return letter;
    });
    node.replaceChildren(...letters);
  } catch (_) {} // Color lookup must never turn successful login into an error.
}
function lock(value) {
  busy = value;
  for (const id of ["login-btn","verify-btn","popup-btn","change-email","retry-pair"])
    el(id).disabled = value;
}
function sdk() {
  if (!auth0Client) auth0Client = new auth0.Auth0Client({
    domain:"https://hi.aesthetic.computer",clientId:CLIENT_ID,
    cacheLocation:"localstorage",useRefreshTokens:true,
    authorizationParams:{redirect_uri:window.location.origin}
  });
  return auth0Client;
}
function authError(error) {
  status(error?.hint || "Try signing in again.", true);
  if (error?.tenant) el("popup-btn").hidden = false;
}
async function claimDevice(token) {
  if (paired || !DEVICE_CODE || !token) return;
  claimToken = token;el("retry-pair").hidden = true;status("Connecting your account…");
  try {
    const response = await fetch("/api/device-pair", {
      method:"POST",headers:{"Content-Type":"application/json","Authorization":"Bearer " + token},
      body:JSON.stringify({action:"claim",code:DEVICE_CODE})
    });
    const data = await response.json();
    if (!response.ok || !data.handle) {
      const missingHandle = data.code === "handle-missing" || data.message === "No handle found for this account";
      const expired = !missingHandle && (data.code === "pair-expired" || data.code === "pair-unavailable" ||
        response.status === 410 || response.status === 404 && /^Code not found/.test(data.message || ""));
      const details = el("status");
      details.className = "err";
      if (missingHandle) {
        details.replaceChildren("This account has no AC handle.",
          step("Use the email for your existing handle."),
          step("Create a handle", "https://aesthetic.computer/imnew"));
        el("popup-btn").hidden = false;
      } else if (expired) {
        details.replaceChildren("This screen code expired.", step("Scan the new code on your device."));
      } else {
        details.textContent = "Could not connect this account.";
      }
      el("retry-pair").hidden = expired;
      return;
    }
    paired = true;
    el("email-form").hidden = el("code-form").hidden = el("popup-btn").hidden = true;
    const handle = document.createElement("span");
    handle.className = "handle ac-handle";
    el("status").replaceChildren("Paired as ", handle,
      step(data.kind === "browser" ? "Return to the game." : "Return to your device to continue."));
    void colorHandle(handle, data.handle);
    el("status").className = "ok";
  } catch (_) {
    status("Could not reach the device service.",true);el("retry-pair").hidden = false;
  }
}
el("email-form").addEventListener("submit", async event => {
  event.preventDefault();if (busy || paired || !DEVICE_CODE) return;
  const address = el("email").value.trim();
  if (!/^[^\\s@]+@[^\\s@]+\\.[^\\s@]+$/.test(address)) {
    status("Enter your email address.",true);el("email").focus();return;
  }
  lock(true);status("Sending your email code…");
  try {
    email = await otp.sendCode(address);
    el("email-form").hidden = true;el("code-form").hidden = false;
    el("email-destination").textContent = "Enter the six digits sent to " + email + ".";
    el("otp").value = "";status("");el("otp").focus();
  } catch (error) {authError(error);} finally {lock(false);}
});
el("code-form").addEventListener("submit", async event => {
  event.preventDefault();if (busy || paired || !DEVICE_CODE) return;
  const code = el("otp").value.replace(/\\s/g, "");
  if (!/^\\d{6}$/.test(code)) {status("Enter the six-digit email code.",true);el("otp").focus();return;}
  lock(true);status("Checking your code…");
  try {
    const session = await otp.verify(email,code);
    if (!session?.access) throw new Error("Missing session");
    await claimDevice(session.access);
  } catch (error) {authError(error);el("otp").focus();} finally {lock(false);}
});
el("change-email").addEventListener("click", () => {
  if (busy || paired) return;
  el("code-form").hidden = true;el("email-form").hidden = false;
  status("");el("email").focus();
});
el("popup-btn").addEventListener("click", async () => {
  if (busy || paired || !DEVICE_CODE) return;
  lock(true);status("Complete sign-in in the new window.");
  try {
    // Called directly from the click: the SDK opens its popup before awaiting.
    const client = sdk();
    await client.loginWithPopup({authorizationParams:{redirect_uri:window.location.origin}});
    await claimDevice(await client.getTokenSilently());
  } catch (_) {status("Try signing in again.",true);}
  finally {lock(false);}
});
el("retry-pair").addEventListener("click", async () => {
  if (busy || paired || !claimToken) return;
  lock(true);try {await claimDevice(claimToken);} finally {lock(false);}
});
async function init() {
  let locked = false;
  if (!DEVICE_CODE) {
    el("email-form").hidden = true;status("Scan a sign-in code on your device to continue.",true);return;
  }
  try {
    const token = await otp.token();
    if (token) {
      if (busy || paired) return;
      locked = true;lock(true);await claimDevice(token);return;
    }
    const client = sdk();
    if (returning) {
      await client.handleRedirectCallback();
      history.replaceState({},"","/api/device-pair-login?code=" + DEVICE_CODE);
    }
    if (await client.isAuthenticated()) {
      if (busy || paired) return;
      locked = true;lock(true);await claimDevice(await client.getTokenSilently());
    }
  } catch (_) {
    // Cached sessions may expire; the native email form remains available.
    status("Sign in with your email to continue.");
  } finally {if (locked) lock(false);}
}
init();
</script>
</body></html>`;

  return {
    statusCode: 200,
    headers: {
      "Content-Type": "text/html",
      "Access-Control-Allow-Origin": "*",
      "Cache-Control": "no-store",
    },
    body: html,
  };
}
