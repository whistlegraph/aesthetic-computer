// Small server-rendered forms also work in the Auth0 phone pairing flow.
// Never trust an identity or target account supplied by the browser.
import { PATH } from "./identity.mjs";

const escape = value => String(value).replace(/[&<>"']/g, c => "&#" + c.charCodeAt(0) + ";");

function card(title, content) {
  return `<!doctype html><html lang="en"><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${escape(title)} · Aesthetic Computer</title>
<style>
@font-face{font-family:AC;src:url("https://assets.aesthetic.computer/type%2Fwebfonts%2Fywft-processing-bold.woff");font-display:swap}
*{box-sizing:border-box}
:root{color-scheme:light dark;--paper:#fdeef5;--ink:#202019;--action:#202019;--on:#fff;--link:#91225f;--edge:#8a6f7d;--field:#fffafc}
@media(prefers-color-scheme:dark){:root{--paper:#1d1522;--ink:#f6eaf2;--action:#ff3fa4;--on:#1d1522;--link:#ff8ac6;--edge:#8f7a99;--field:#120d16}}
body{margin:0;padding:20px 12px;display:flex;min-height:100svh;background:#50465a url(https://oven.aesthetic.computer/kidlisp-backdrop.webp) center/cover fixed;color:var(--ink);font:18px/1.3 AC,system-ui,sans-serif}
main{margin:auto;max-width:100%;width:400px;min-width:0;border:4px solid #ff3fa4;border-radius:20px;background:var(--paper);padding:clamp(18px,6vw,32px);box-shadow:0 18px 50px #140a1e73;text-align:center;overflow-wrap:anywhere}
h1{font:inherit;font-size:1.5em;line-height:1.12;margin:0 0 22px}
p{margin:16px 0;font:16px/1.45 system-ui,sans-serif}
img{display:block;margin:0 auto 16px;border-radius:50%}
label{display:block;text-align:left;margin:0 0 7px}
input,button,a{display:block;width:100%;color:inherit;font:inherit;border-radius:8px;min-height:48px}
input{font:17px system-ui,sans-serif;background:var(--field);border:1px solid var(--edge);padding:12px}
button,a{margin-top:12px;cursor:pointer;background:var(--action);color:var(--on);border:0;padding:12px;text-decoration:none}
.secondary{background:none;color:inherit;border:1px solid var(--edge)}
.cancel{background:none;color:var(--link);margin-bottom:-10px}
:focus-visible{outline:3px solid var(--link);outline-offset:3px}
button:hover,a:hover{text-decoration:underline;text-underline-offset:3px}
</style><main><h1>${escape(title)}</h1>${content}</main></html>`;
}

function form(tx, body) {
  return `<form method="post" action="${PATH}/continue">
    <input type="hidden" name="csrf" value="${tx.csrf}">${body}
    <button class="cancel" name="choice" value="cancel" formnovalidate>Cancel</button></form>`;
}

function person(profile) {
  return `${profile.avatar ? `<img src="${escape(profile.avatar)}" referrerpolicy="no-referrer" width="72" height="72" alt="">` : ""}
    ${profile.displayName ? `<bdi>${escape(profile.displayName)}</bdi><br>` : ""}
    <bdi>${profile.handle ? "@" + escape(profile.handle) : "Bluesky account"}</bdi>`;
}

export function page(tx, alert = "") {
  const error = alert ? `<p role="alert">${escape(alert)}</p>` : "";
  const account = tx.account ? "@" + escape(tx.account.handle) : "";
  switch (tx.step) {
    case "start":
      return card(account ? "Connect Bluesky to " + account : "Sign in with Bluesky", form(tx, `
        <label for="handle">Bluesky handle (optional)</label>
        <input id="handle" name="handle" placeholder="@you.bsky.social" maxlength="254" autocomplete="username" autocapitalize="none" spellcheck="false">
        ${error}<p>AC reads your public handle, name and avatar. It can’t post for you.</p>
        <button name="choice" value="start">Continue to Bluesky</button>`));
    case "choose":
      return card("Join Aesthetic Computer", form(tx, `${person(tx.profile)}
        <p>You’ll sign in with Bluesky. Choose your AC handle next.</p>
        <button name="choice" value="create">Create an AC account</button>
        <button class="secondary" name="choice" value="existing">I have an AC account</button>`));
    case "manage":
      return card("Connect Bluesky", form(tx, `<p>Sign in with your usual AC login to manage your Bluesky connection.</p>
        <button name="choice" value="existing">Sign in to AC</button>`));
    case "confirm":
      return card("Connect to " + account + "?", form(tx, `${person(tx.profile)}
        <p>You’ll be able to sign in to ${account} with this Bluesky account. Your AC handle and artwork stay the same.</p>
        <button name="choice" value="link">Connect Bluesky</button>`));
    case "disconnect":
      return card("Bluesky on " + account, form(tx, `${person(tx.profile)}
        <p>Disconnecting removes this sign-in method. Your other AC login will still work.</p>
        <button name="choice" value="disconnect">Disconnect Bluesky</button>`));
    default: throw Error("Unknown sign-in step");
  }
}

export const done = title => card(title, '<a href="/prompt">Return to AC</a>');
export const failed = message => card("Couldn’t sign in", `<p role="alert">${escape(message)}</p><a href="/hi">Return to sign-in</a>`);
