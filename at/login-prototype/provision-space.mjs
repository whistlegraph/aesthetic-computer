import { createServer } from "node:http";
import { randomBytes } from "node:crypto";
import { memoryStore } from "./link-flow.mjs";
import { authority, catalogOrigin, catalogScope, enablePolicyCheck, inviteOnly, origin as setupOrigin, readPolicy, scope as setupScope, space, spaceClient, spaceType } from "./space-client.mjs";

const catalog = process.argv.includes("--catalog");
const origin = catalog ? catalogOrigin : setupOrigin;
const scope = catalog ? catalogScope : setupScope;
const sessions = memoryStore();
const client = spaceClient(sessions, catalog);
const policy = { $type: "com.atproto.memberspace.policy", publicRead: false, publicWrite: false };

async function ensureSpace(session) {
  if (session.did !== authority) throw Error("Sign in as @aesthetic.computer.");
  const read = () => readPolicy(session);
  let response = await read();
  let record = await response.json();
  if (!catalog && record.error === "SpaceNotFound") {
    const created = await session.fetchHandler("/xrpc/com.atproto.space.createSpace", {
      method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ spaceType, skey: "self", policy }),
    });
    const result = await created.json();
    if (result.space !== space && result.error !== "SpaceAlreadyExists") throw Error("Space creation failed: " + (result.error || created.status));
    response = await read();
    record = await response.json();
  }
  if (!response.ok) throw Error("Space verification failed: " + (record.error || response.status));
  if (!inviteOnly(record.policy)) {
    throw Error("An existing Space has a different policy. Its policy was preserved.");
  }
}

const server = createServer(async (req, res) => {
  res.setHeader("Cache-Control", "no-store");
  res.setHeader("Referrer-Policy", "same-origin");
  res.setHeader("X-Frame-Options", "DENY");
  const reply = (status, body, type = "text/plain") => {
    res.writeHead(status, { "Content-Type": type + "; charset=utf-8" }).end(body);
  };
  if (req.headers.host !== new URL(origin).host) return reply(403, "Use the local setup address.");
  const url = new URL(req.url, origin);
  try {
    if (req.method === "GET" && url.pathname === "/") {
      const purpose = catalog ? 'Authorize the archive to sync published tape and generated KidLisp links in the existing Space.' : 'Sign in as @aesthetic.computer to create an invite-only Space. Aesel will check its access policy every four hours.';
      return reply(200, `<meta charset="utf-8"><title>Aesthetic Computer Space</title><h1>Aesthetic Computer Space</h1><p>${purpose}</p><form method="post" action="/start"><button>Continue to Bluesky</button></form>`, "text/html");
    }
    if (req.method === "POST" && url.pathname === "/start" && req.headers.origin === origin) {
      const state = randomBytes(32).toString("hex");
      const location = await client.authorize(authority, { scope, state });
      res.writeHead(303, { Location: String(location), "Set-Cookie": `space_setup=${state}; HttpOnly; SameSite=Lax; Path=/; Max-Age=600` }).end();
      return;
    }
    if (req.method === "GET" && url.pathname === "/callback") {
      const cookie = /(?:^|; )space_setup=([0-9a-f]{64})(?:;|$)/.exec(req.headers.cookie || "");
      if (!cookie) return reply(403, "Start sign-in again from this browser.");
      const { session, state } = await client.callback(url.searchParams);
      try {
        if (state !== cookie[1]) throw Error("Start sign-in again from this browser.");
        await ensureSpace(session);
        await enablePolicyCheck(await sessions.get(authority), catalog);
      } catch (error) {
        await session.signOut().catch(() => {});
        throw error;
      }
      reply(200, (catalog ? "Authorized the AC artwork archive" : "Verified invite-only Space for @aesthetic.computer") + "\n" + space);
      console.log("Verified", space);
      server.close();
      return;
    }
    reply(404, "Unknown request.");
  } catch (error) {
    const message = /^(Space (verification|creation) failed: [\w-]+|Sign in as @aesthetic\.computer\.|An existing Space has a different policy\. Its policy was preserved\.)$/.test(error.message)
      ? error.message : "Sign-in could not finish. Start again from the setup page.";
    reply(400, message);
  }
});
server.listen(Number(new URL(origin).port), "127.0.0.1", () => console.log(origin));
