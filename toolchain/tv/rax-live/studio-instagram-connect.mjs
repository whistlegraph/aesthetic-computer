// Trade a Facebook Login code for Whistlegraph's Page token and keep it in
// the vault. One JSON object in on stdin, one out. Never print a token,
// the code or the app's secret.
import { readFile, writeFile, rename, lstat } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";

const app = "1239696844916218";
const pageId = "1289868754211907";
const account = "whistlegraph";
const pages = ["https://aesthetic.computer/rax/live-connect", "https://rax.ac/live-connect"];
const fail = error => { throw Object.assign(Error(error), { reason:error }); };
const tokenLike = s => typeof s === "string" && /^[A-Za-z0-9_.~+/=-]{35,4096}$/.test(s);

export async function graph(path, params, request = fetch) {
  const url = new URL("https://graph.facebook.com/v27.0/" + path);
  url.search = new URLSearchParams(params);
  try {
    const res = await request(url, { redirect:"error", signal:AbortSignal.timeout(9000) });
    const value = await res.json();
    if (res.ok && value && !value.error) return value;
  } catch {}
  fail("connect-failed");
}

// The Page token made from a long-lived user token does not expire.
export async function pageGrant({ code, page }, secret, call = graph) {
  if (!pages.includes(page) || typeof code !== "string" || !/^[A-Za-z0-9_-]{20,800}$/.test(code)) fail("invalid-request");
  const first = await call("oauth/access_token", { client_id:app, client_secret:secret, redirect_uri:page, code });
  if (!tokenLike(first.access_token)) fail("connect-failed");
  const long = await call("oauth/access_token", { grant_type:"fb_exchange_token", client_id:app,
    client_secret:secret, fb_exchange_token:first.access_token });
  if (!tokenLike(long.access_token)) fail("connect-failed");
  const found = await call(pageId, { fields:"access_token,instagram_business_account{id,username}", access_token:long.access_token });
  const ig = found.instagram_business_account;
  if (ig?.username !== account || !/^[1-9][0-9]{4,29}$/.test(ig.id) || !tokenLike(found.access_token)) fail("wrong-account");
  return { token:found.access_token, user:ig.id };
}

// Replace only the two Live API lines. Every other line of the vault file stays.
export function withGrant(env, { token, user }) {
  const kept = env.split("\n").filter(line => !/^WHISTLEGRAPH_IG_LIVE_(PAGE_TOKEN|USER_ID)=/.test(line));
  while (kept.length && kept.at(-1) === "") kept.pop();
  return [...kept, "WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=" + token, "WHISTLEGRAPH_IG_LIVE_USER_ID=" + user, ""].join("\n");
}

if (import.meta.main) {
  process.umask(0o077);
  let result;
  try {
    let input = "";
    for await (const chunk of process.stdin) { input += chunk; if (input.length > 2048) fail("invalid-request"); }
    const secretPath = join(homedir(), ".cache/rax-ig-app-secret");
    const info = await lstat(secretPath).catch(() => fail("connect-failed"));
    if (!info.isFile() || info.mode & 0o077) fail("connect-failed");
    const secret = (await readFile(secretPath, "utf8")).trim();
    if (!/^[0-9a-f]{32}$/.test(secret)) fail("connect-failed");
    const grant = await pageGrant(JSON.parse(input), secret);
    const path = join(process.env.AC_VAULT || join(homedir(), "aesthetic-computer/aesthetic-computer-vault"),
      "whistlegraph/instagram.env");
    const next = withGrant(await readFile(path, "utf8"), grant);
    await writeFile(path + ".next", next, { mode:0o600 });
    await rename(path + ".next", path);
    result = { ok:true, state:"connected", channels:{ instagram:"live-api" } };
  } catch (error) { result = { ok:false, error:error.reason || "connect-failed" }; }
  console.log(JSON.stringify(result));
}
