// Forgejo public-client OAuth, or a seat-provided personal token bound to this host.
import { createHash, randomBytes } from "node:crypto";
import { createServer } from "node:http";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
const run = promisify(execFile);
const origin = "https://git.nela.computer";
const callback = "http://127.0.0.1:48639/callback";
let session, pending;

async function credential() {
  if (session && session.until > Date.now()) return ["Bearer", session.token];
  if (process.env.NCCD_FORGE_TOKEN) return ["token", process.env.NCCD_FORGE_TOKEN];
  if (process.env.NCCD_FORGE_CREDENTIAL) {
    try {
      const { stdout } = await run("gpg", ["--batch", "--quiet", "--pinentry-mode", "error", "--decrypt", "--", process.env.NCCD_FORGE_CREDENTIAL], { timeout: 8000 });
      const record = JSON.parse(stdout);
      if (record.host === origin && record.token) return ["token", record.token];
    } catch { /* No decrypted payload leaves this process. */ }
  }
  throw new Error("Forgejo credential unavailable. Use auth forgejo.");
}

export async function forge(path, method = "GET") {
  const [kind, secret] = await credential();
  const response = await fetch(origin + "/api/v1/" + path, {
    method, headers: { Authorization: kind + " " + secret }, redirect: "error", signal: AbortSignal.timeout(15000),
  });
  if (!response.ok) throw new Error("Forgejo returned HTTP " + response.status);
  if (response.status !== 204) return response.json();
}

export async function signIn() {
  const client = process.env.NCCD_FORGE_CLIENT_ID;
  if (!client) {
    const user = await forge("user").catch(() => null);
    if (user) return { authenticated: true, user: user.login };
    throw new Error("Register a public Forgejo OAuth app with redirect URI " + callback + " and set NCCD_FORGE_CLIENT_ID.");
  }
  if (pending) return { status: "Finish sign-in in your browser." };
  const verifier = randomBytes(48).toString("base64url");
  const state = randomBytes(24).toString("hex");
  const url = new URL("/login/oauth/authorize", origin);
  url.search = new URLSearchParams({ client_id: client, redirect_uri: callback, response_type: "code",
    state, code_challenge: createHash("sha256").update(verifier).digest("base64url"), code_challenge_method: "S256" });
  let consumed = false;
  const server = createServer(async (req, res) => {
    const incoming = new URL(req.url, callback);
    if (req.method !== "GET" || req.headers.host !== new URL(callback).host ||
        incoming.origin + incoming.pathname !== callback || consumed || incoming.searchParams.get("state") !== state) {
      res.writeHead(400).end(); return;
    }
    consumed = true;
    try {
      const code = incoming.searchParams.get("code");
      if (!code) throw new Error();
      const response = await fetch(origin + "/login/oauth/access_token", { method: "POST", redirect: "error",
        signal: AbortSignal.timeout(12000), body: new URLSearchParams({ client_id: client, redirect_uri: callback,
          grant_type: "authorization_code", code, code_verifier: verifier }) });
      if (!response.ok) throw new Error();
      const data = await response.json();
      if (!data.access_token || !(data.expires_in > 0)) throw new Error();
      session = { token: data.access_token, until: Date.now() + data.expires_in * 1000 };
      res.end("Signed in to NCC Forgejo. Return to your MCP client.");
    } catch { res.writeHead(400).end("Sign-in did not complete. Start auth forgejo again."); }
    finally { server.close(); }
  });
  pending = true;
  const timer = setTimeout(() => server.close(), 180000);
  server.once("close", () => { clearTimeout(timer); pending = false; });
  try {
    await new Promise((resolve, reject) => server.once("error", reject).listen(48639, "127.0.0.1", resolve));
    await run("/usr/bin/open", [url.href]);
    return { status: "Complete the NCC Forgejo sign-in in your browser, then check status." };
  } catch {
    clearTimeout(timer); pending = false; server.close();
    throw new Error("Could not open the Forgejo sign-in or its local callback.");
  }
}
