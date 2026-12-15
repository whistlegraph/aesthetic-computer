// AC OAuth endpoints, 26.10.19 — see backend/ac-oauth.mjs for the turnstile.
//
//   GET  /.well-known/oauth-authorization-server   metadata (RFC 8414)
//   POST /oauth/register                           dynamic registration (RFC 7591)
//   GET  /oauth/authorize                          the link page
//   POST /oauth/link                               the link page's whoami / approve / deny
//   POST /oauth/token                              code and refresh grants

const AUTH0_CLIENT_ID = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt"; // the aesthetic SPA

const cors = {
  "Access-Control-Allow-Origin": "*",
  "Access-Control-Allow-Methods": "GET, POST, OPTIONS",
  "Access-Control-Allow-Headers": "Authorization, Content-Type",
};
const json = (statusCode, value, extra = {}) => ({
  statusCode,
  headers: { "Content-Type": "application/json", "Cache-Control": "no-store", ...cors, ...extra },
  body: JSON.stringify(value),
});
const oauthError = (error) =>
  json(error.status || 500, error.oauth
    ? { error: error.oauth, error_description: error.message }
    : { error: "server_error", error_description: "Linking is unavailable right now" });

function readBody(event) {
  const body = event.body || "";
  if (body.length > 20000) return null;
  const type = (event.headers?.["content-type"] || "").toLowerCase();
  if (type.includes("application/x-www-form-urlencoded"))
    return Object.fromEntries(new URLSearchParams(body));
  try { return body ? JSON.parse(body) : {}; } catch { return null; }
}

// A public client may still send HTTP Basic with an empty or ignored secret.
function basicClientId(headers = {}) {
  const value = headers.authorization || "";
  if (!value.startsWith("Basic ")) return undefined;
  try { return decodeURIComponent(Buffer.from(value.slice(6), "base64").toString().split(":")[0]); }
  catch { return undefined; }
}

export async function verifiedUser(headers) {
  // A product token cannot consent to another product on the account.
  if (/^Bearer\s+act_/i.test(headers?.authorization || ""))
    throw Object.assign(Error("Sign in with AC to link a connector."), { status: 401 });
  const [{ authorize }, { fighterIdentity }, { resolveNoPaintAccount }] = await Promise.all([
    import("../../backend/authorization.mjs"),
    import("../../backend/oskiewar-identity.mjs"),
    import("../../backend/nopaint-account.mjs"),
  ]);
  return resolveNoPaintAccount(headers, { authorize, identity: fighterIdentity });
}

// The Braincell balance the link page shows beside the handle. A slow or
// failed read leaves it out: the count is a courtesy, linking never waits on it.
export async function braincellsFor(sub, read = readBalance) {
  let timer;
  try {
    const value = await Promise.race([read(sub), new Promise((resolve) => { timer = setTimeout(resolve, 3000, null); })]);
    return Number.isSafeInteger(value) && value >= 0 ? value : null;
  } catch { return null; }
  finally { clearTimeout(timer); }
}
async function readBalance(sub) {
  const [{ connect }, { balance }] = await Promise.all([
    import("../../backend/database.mjs"), import("../../backend/aesel-paid-credits.mjs")]);
  const connection = await connect();
  try { return Math.floor(await balance(sub, connection.db.collection("ac-credit-wallets"))); }
  finally { await connection.disconnect(); }
}

const escape = (value) => String(value).replace(/[&<>"']/g, (c) =>
  ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]);

function page(title, body, status = 200) {
  return {
    statusCode: status,
    headers: { "Content-Type": "text/html; charset=utf-8", "Cache-Control": "no-store",
      "X-Frame-Options": "DENY", "Content-Security-Policy": "frame-ancestors 'none'" },
    body: `<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1"><title>${escape(title)}</title>
<link rel="stylesheet" href="/auth0/page.css">
<style>
.ac-card{font:16px/1.45 ui-monospace,Menlo,monospace;overflow-wrap:anywhere}
.ac-card h1{margin:10px 0 16px;font:600 21px/1.3 ui-monospace,Menlo,monospace}
.dim{font-size:14px;color:#5f5c56}.err{color:#b3261e}
.ac-card p{margin:10px 0}
.ac-card ul{width:fit-content;max-width:100%;text-align:left;font-size:15px;margin:0 auto;padding-left:1.25em}
.ac-card li::marker{color:#a32770}
.ac-card .identity{font-size:21px}
.ac-card #as{margin-bottom:4px}
#cells img{vertical-align:-2px}
#cells{margin-top:0}
#status:empty{display:none}
#signin input{margin-top:12px}
.ac-card .options{display:flex;justify-content:space-evenly;flex-wrap:wrap;margin:8px 0 -8px}
.ac-card .options button{width:auto;min-height:44px;margin:0;padding:6px;border:0;box-shadow:none;background:none;color:var(--link-color);font:inherit;font-size:14px;text-decoration:underline;text-underline-offset:3px}
</style></head><body class="ac-page"><main class="ac-card">${body}</main></body></html>`,
  };
}

export function linkPage({ client, product, request }) {
  const host = new URL(client.redirect).host;
  const brand = product.name === "Aesthetic.Computer"
    ? 'Aesthetic<span class="ac-dot">.</span>Computer' : escape(product.name);
  return page(`Link ${product.name}`, `
<div class="identity">${brand}</div>
<h1>Link <bdi>${escape(client.name)}</bdi>?</h1>
<ul aria-label="Access requested">${product.permissions.map(line => `<li>${escape(line)}</li>`).join("")}</ul>
<p class="dim">Returns to <bdi>${escape(host)}</bdi></p>
<section id="who" hidden><p id="as"></p><p id="cells" class="dim" hidden><img src="/aesthetic.computer/braincell.svg" alt="" width="14" height="14"> <span id="count"></span><span id="more" hidden> · <a href="/braincells" target="_blank" rel="noopener">get braincells</a></span></p><button class="go" id="approve">Link</button></section>
<section id="signin" hidden>
  <input id="email" type="email" autocomplete="email" aria-label="Email" placeholder="Email">
  <button class="go" id="send">Email me a code</button>
  <div id="codebox" hidden><input id="code" inputmode="numeric" autocomplete="one-time-code" aria-label="Six-digit code" placeholder="Six-digit code"><button class="go" id="verify">Sign in</button></div>
</section>
<div class="options">
  <button id="other" hidden>Switch account</button>
  <button id="change" hidden>Change email</button>
  <button id="deny">Cancel</button>
</div>
<p id="status" role="status" class="dim"></p>
<script type="application/json" id="request">${JSON.stringify(request).replace(/</g, "\\u003c")}</script>
<script type="module">
import { otpSignIn } from "/aesthetic.computer/lib/auth0-otp.mjs";
const $ = (id) => document.getElementById(id);
const request = JSON.parse($("request").textContent);
const otp = otpSignIn({ clientId: "${AUTH0_CLIENT_ID}" });
const say = (text, error) => { $("status").textContent = text || ""; $("status").className = error ? "err" : "dim"; };
let token = null, ignoreSpa = false;
async function spaToken() {
  let cached = false;
  try { cached = Object.keys(localStorage).some((key) => key.startsWith("@@auth0spajs@@")); } catch {}
  if (!cached || ignoreSpa) return null;
  await new Promise((resolve, reject) => document.head.append(Object.assign(document.createElement("script"),
    { src: "/aesthetic.computer/dep/auth0-spa-js.production.js", onload: resolve, onerror: reject })));
  const spa = await window.auth0.createAuth0Client({ domain: "https://hi.aesthetic.computer", clientId: "${AUTH0_CLIENT_ID}",
    cacheLocation: "localstorage", useRefreshTokens: true, authorizationParams: { redirect_uri: location.origin } });
  return (await spa.isAuthenticated()) ? spa.getTokenSilently() : null;
}
async function link(action) {
  const response = await fetch("/oauth/link", { method: "POST", cache: "no-store",
    headers: { "Content-Type": "application/json", ...(token ? { Authorization: "Bearer " + token } : {}) },
    body: JSON.stringify({ action, request }) });
  const result = await response.json();
  if (!response.ok) throw Error(result.error_description || result.error || "Linking failed");
  return result;
}
async function show() {
  say("");
  try { token = (await otp.token()) || (await spaToken().catch(() => null)); } catch { token = null; }
  if (token) {
    try {
      const { handle, braincells } = await link("whoami");
      const name = Object.assign(document.createElement("span"), { className: "ac-handle", textContent: handle });
      $("as").replaceChildren(name);
      // Colours only, and never in the way: the name is already on the page, and a
      // failed load must not stop this script, which is the whole consent step.
      import("/auth0/handle.mjs").then((m) => m.paintHandle(name)).catch(() => {});
      $("cells").hidden = braincells == null;
      if (braincells != null) {
        $("count").textContent = braincells.toLocaleString() + (braincells === 1 ? " braincell" : " braincells");
        $("more").hidden = braincells > 0;
      }
      $("change").hidden = true; $("other").hidden = $("who").hidden = false; $("signin").hidden = true; return;
    } catch (error) { say(error.message, true); }
  }
  $("other").hidden = $("who").hidden = true; $("signin").hidden = false;
  emailStep();
}
function emailStep() {
  $("change").hidden = $("codebox").hidden = true;
  $("email").hidden = $("send").hidden = false;
  $("code").value = "";
}
$("change").onclick = () => { emailStep(); say(""); $("email").focus(); };
$("send").onclick = async () => {
  try {
    await otp.sendCode($("email").value);
    $("email").hidden = $("send").hidden = true;
    $("change").hidden = $("codebox").hidden = false;
    say("Check " + $("email").value);
    $("code").focus();
  }
  catch (error) { say(error.hint || error.message, true); }
};
$("verify").onclick = async () => {
  try { await otp.verify($("email").value, $("code").value); await show(); }
  catch (error) { say(error.hint || error.message, true); }
};
$("other").onclick = () => { otp.forget(); ignoreSpa = true; token = null; show(); };
$("approve").onclick = async () => {
  try { say("Linking…"); location.assign((await link("approve")).redirect); }
  catch (error) { say(error.message, true); }
};
$("deny").onclick = async () => {
  try { location.assign((await link("deny")).redirect); } catch (error) { say(error.message, true); }
};
show();
</script>`);
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return { statusCode: 204, headers: cors, body: "" };
  const path = event.path || "";
  const { acOAuth, authorizationServerMetadata } = await import("../../backend/ac-oauth.mjs");

  if (path.startsWith("/.well-known/oauth-authorization-server"))
    return json(200, authorizationServerMetadata(), { "Cache-Control": "public, max-age=3600" });

  try {
    const oauth = await acOAuth();

    if (path === "/oauth/authorize" && event.httpMethod === "GET") {
      try {
        return linkPage(await oauth.checkRequest(event.queryStringParameters || {}));
      } catch (error) {
        if (error.redirect) return { statusCode: 302, headers: { Location: error.redirect }, body: "" };
        if (!error.oauth) throw error;
        return page("Can't link", `<h1>Can't link</h1><p>${escape(error.message)}</p>`, 400);
      }
    }

    if (event.httpMethod !== "POST") return json(405, { error: "invalid_request", error_description: "POST only" });
    const body = readBody(event);
    if (!body) return json(400, { error: "invalid_request", error_description: "Unreadable body" });

    if (path === "/oauth/register") return json(201, await oauth.register(body));

    if (path === "/oauth/token")
      return json(200, await oauth.token({ ...body, client_id: body.client_id || basicClientId(event.headers) }));

    if (path === "/oauth/link") {
      if (body.action === "deny") return json(200, { redirect: await oauth.deny(body.request || {}) });
      let user;
      try { user = await verifiedUser(event.headers); }
      catch (error) { return json(error.status || 401, { error: "login_required", error_description: error.message }); }
      if (body.action === "whoami") return json(200, { handle: user.handle, braincells: await braincellsFor(user.sub) });
      if (body.action === "approve")
        return json(200, { redirect: await oauth.approve(body.request || {}, { sub: user.sub, handle: user.handle }) });
      return json(400, { error: "invalid_request", error_description: "Unknown action" });
    }

    return json(404, { error: "invalid_request", error_description: "Not found" });
  } catch (error) {
    if (!error.oauth) console.error("AC OAuth failed:", error);
    return oauthError(error);
  }
}
