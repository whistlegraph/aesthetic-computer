#!/usr/bin/env node
// Auth0 Universal Login supplies the button on both AC and rax.ac. Configure
// the connection disabled, then enable only for the shared browser app.
import { spawnSync } from "node:child_process";
import { appendFileSync, readFileSync } from "node:fs";
import { generateKeyPairSync } from "node:crypto";
import { parseEnv } from "node:util";
import { pathToFileURL } from "node:url";
import { BASE } from "./identity.mjs";
import { CALLBACK, CLIENT, SPA, TENANT } from "./auth0.mjs";
import { clientSecret } from "./storage.mjs";

function fetchUserProfile(accessToken, context, callback) {
  request.get({
    url: "https://aesthetic.computer/api/bluesky-login/userinfo",
    headers: { Authorization: "Bearer " + accessToken },
    json: true, timeout: 6000, followRedirect: false,
  }, (error, response, profile) => {
    if (error || !response || response.statusCode !== 200 || !profile || !/^[a-f0-9]{32}$/.test(profile.user_id || "")) {
      return callback(new Error("Bluesky sign-in expired"));
    }
    const { user_id, name, nickname, picture } = profile;
    callback(null, { user_id, ...(name && { name }), ...(nickname && { nickname }), ...(picture && { picture }) });
  });
}

export function connection(root) {
  return {
    display_name: "Bluesky",
    options: {
      client_id: CLIENT, client_secret: clientSecret(root), scope: "profile", pkce_enabled: true,
      authorizationURL: BASE + "/authorize", tokenURL: BASE + "/token",
      icon_url: "https://web-cdn.bsky.app/static/favicon-32x32.png",
      scripts: { fetchUserProfile: fetchUserProfile.toString() },
    },
  };
}

function cli(args, body) {
  const result = spawnSync("auth0", [...args, "--no-input", "--json", ...(body ? ["--data", "@-"] : [])], {
    input: body ? JSON.stringify(body) : undefined, encoding: "utf8", timeout: 30000,
  });
  if (result.status !== 0) {
    if (/session_expired/.test(result.stderr || "")) throw Error("Auth0 session expired. Run auth0 login for the aesthetic tenant.");
    throw Error("Auth0 could not complete " + args.join(" ") + ". Check the active tenant and permissions.");
  }
  try { return JSON.parse(result.stdout || "null"); }
  catch { throw Error("Unexpected Auth0 response"); }
}
const api = (method, path, data) => cli(["api", method, path], data);

export async function configure(mode, { call = api, env = {}, request = fetch } = {}) {
  const found = await call("get", "connections?name=bluesky&fields=id,name,strategy,options");
  const existing = found.find(c => c.name === "bluesky");
  if (existing && (existing.strategy !== "oauth2" || existing.options.client_id !== CLIENT ||
      existing.options.authorizationURL !== BASE + "/authorize")) throw Error("Unrelated Bluesky connection. Leaving it untouched.");
  if (mode === "--disable") {
    if (existing) await call("patch", "connections/" + existing.id + "/clients", [{ client_id: SPA, status: false }]);
    return "Bluesky disabled for the AC browser app.";
  }
  const app = await call("get", "clients/" + SPA + "?fields=callbacks");
  const registered = app.callbacks.includes(CALLBACK);
  if (mode === "--check") return `Bluesky connection ${existing ? "found" : "missing"}. Account callback ${registered ? "registered" : "missing"}.`;
  if (mode === "--configure") {
    const settings = connection(env.AUTH0_M2M_SECRET);
    if (!registered) await call("patch", "clients/" + SPA, { callbacks: [...app.callbacks, CALLBACK] });
    if (existing) await call("patch", "connections/" + existing.id, settings);
    else await call("post", "connections", { name: "bluesky", strategy: "oauth2", enabled_clients: [], ...settings });
    return "Configured Bluesky. Existing app enablement is unchanged.";
  }
  if (mode !== "--enable" || !existing || !registered || existing.options.pkce_enabled !== true ||
      existing.options.tokenURL !== BASE + "/token" || existing.options.scope !== "profile" ||
      existing.options.scripts?.fetchUserProfile?.trim() !== fetchUserProfile.toString()) {
    throw Error("Configure the connection and callback first.");
  }
  const bindings = await call("get", "actions/triggers/post-login/bindings");
  const id = bindings.bindings.find(b => b.action?.name === "ask-handle")?.action.id;
  if (!id) throw Error("Bind the ask-handle Action first.");
  const action = await call("get", "actions/actions/" + id);
  const expected = readFileSync(new URL("../auth0-forms/ask-handle.js", import.meta.url), "utf8");
  let deployed = action.deployed_version;
  if (deployed?.id && !deployed.code) deployed = await call("get", "actions/actions/" + id + "/versions/" + deployed.id);
  if (deployed?.code?.trim() !== expected.trim() || deployed.deployed === false ||
      !["BLUESKY_SECRET", "FORM_ID"].every(name => deployed.secrets?.some(s => s.name === name))) {
    throw Error("Deploy the current ask-handle Action and its secrets first.");
  }
  const get = async path => {
    const res = await request(BASE + path, { redirect: "error", signal: AbortSignal.timeout(8000) });
    return res.ok && res.json();
  };
  const [metadata, jwks] = await Promise.all([get("/client-metadata.json"), get("/jwks.json")]);
  if (metadata?.client_id !== BASE + "/client-metadata.json" || metadata.scope !== "atproto" ||
      metadata.redirect_uris?.[0] !== BASE + "/callback" || metadata.jwks_uri !== BASE + "/jwks.json" ||
      !jwks?.keys?.some(key => key.crv === "P-256" && key.x && key.y && !key.d)) throw Error("The identity service is not ready.");
  await call("patch", "connections/" + existing.id + "/clients", [{ client_id: SPA, status: true }]);
  return "Enabled Bluesky for AC and Rax.";
}

async function main([mode = "--check", ...rest]) {
  if (rest.length || !["--check", "--prepare-key", "--configure", "--enable", "--disable"].includes(mode)) {
    throw Error("Use --check, --prepare-key, --configure, --enable or --disable.");
  }
  const file = new URL("../../../aesthetic-computer-vault/lith/.env", import.meta.url);
  const env = ["--prepare-key", "--configure"].includes(mode) ? parseEnv(readFileSync(file, "utf8")) : {};
  if (mode === "--prepare-key") {
    if (env.AC_BLUESKY_PRIVATE_KEY) return "Signing key already exists.";
    const { privateKey } = generateKeyPairSync("ec", { namedCurve: "P-256" });
    const der = privateKey.export({ format: "der", type: "pkcs8" });
    appendFileSync(file, "\nAC_BLUESKY_PRIVATE_KEY=" + der.toString("base64") + "\n");
    return "Added a signing key to the private Lith environment. Enablement is unchanged.";
  }
  const active = cli(["tenants", "list"]).find(t => t.active)?.name;
  if (active !== new URL(TENANT).hostname) throw Error("Select the aesthetic Auth0 tenant first.");
  return configure(mode, { env });
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  main(process.argv.slice(2)).then(console.log).catch(error => { console.error(error.message); process.exitCode = 1; });
}
