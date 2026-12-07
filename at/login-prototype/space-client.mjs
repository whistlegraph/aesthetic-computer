import { randomUUID } from "node:crypto";
import { mkdir, readFile, rename, rm, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { buildAtprotoLoopbackClientMetadata, NodeOAuthClient, requestLocalLock } from "@atproto/oauth-client-node";
import { memoryStore } from "./link-flow.mjs";
import { guardedFetch } from "./oauth.mjs";

export const origin = "http://127.0.0.1:4288";
export const authority = "did:plc:k3k3wknzkcnekbnyde4dbatz";
export const spaceType = "computer.aesthetic.space";
export const space = `at:space/${authority}/${spaceType}/self`;
export const scope = `atproto space:${spaceType}?skey=self&manage=create&action=read_self&collection=com.atproto.space.policy`;
const dir = join(homedir(), ".local", "state", "aesthetic-computer", "at-space");
export const catalogOrigin = "http://127.0.0.1:4289";
export const catalogCollection = "computer.aesthetic.artwork";
export const catalogScope = `atproto space:${spaceType}?skey=self&action=read_self&collection=com.atproto.space.policy space:${spaceType}?skey=self&action=read_self&action=create&action=update&action=delete&collection=${catalogCollection}`;
function fileStore(name) {
  const file = join(dir, name);

  return {
    async get(did) {
      if (did !== authority) return;
      try { return JSON.parse(await readFile(file, "utf8")); }
      catch (error) { if (error.code !== "ENOENT") throw error; }
    },
    async set(did, value) {
      if (did !== authority) throw Error("Sign in as @aesthetic.computer.");
      await mkdir(dir, { mode: 0o700, recursive: true });
      const tmp = file + "." + randomUUID();
      await writeFile(tmp, JSON.stringify(value), { mode: 0o600, flag: "wx" });
      await rename(tmp, file);
    },
    async del(did) { if (did === authority) await rm(file, { force: true }); },
  };
}
const sessionStore = fileStore("session.json");
const catalogStore = fileStore("catalog-session.json");
export function spaceClient(store, catalog = false) {
  const clientOrigin = catalog ? catalogOrigin : origin;
  const clientScope = catalog ? catalogScope : scope;
  return new NodeOAuthClient({
    clientMetadata: buildAtprotoLoopbackClientMetadata({ redirect_uris: [clientOrigin + "/callback"], scope: clientScope }),
    stateStore: memoryStore(), sessionStore: store ?? (catalog ? catalogStore : sessionStore), requestLock: requestLocalLock, fetch: guardedFetch,
  });
}
export const readPolicy = (session) =>
  session.fetchHandler("/xrpc/com.atproto.space.getSpace?" + new URLSearchParams({ space }));
export const inviteOnly = (policy) =>
  policy?.$type === "com.atproto.memberspace.policy" && !policy.publicRead && !policy.publicWrite;

// Save only after the browser, DID and returned policy have all been checked.
export async function enablePolicyCheck(value, catalog = false) {
  await (catalog ? catalogStore : sessionStore).set(authority, value);
}

export async function checkPolicy() {
  if (!await sessionStore.get(authority)) return { ok: null, state: "awaiting owner sign-in" };
  const session = await spaceClient().restore(authority);
  const response = await readPolicy(session);
  return { ok: response.ok && inviteOnly((await response.json()).policy), status: response.status };
}
