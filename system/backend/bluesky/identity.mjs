// AT credentials last for one callback. Only the DID and a small public profile
// cross into AC. Never use a handle (or a PDS-supplied email) as proof of login.
import { JoseKey, NodeOAuthClient, requestLocalLock } from "@atproto/oauth-client-node";
import { createHash, createPrivateKey } from "node:crypto";
import { validateHandle } from "../../public/aesthetic.computer/lib/text.mjs";

export const ORIGIN = "https://aesthetic.computer";
export const PATH = "/api/bluesky-login";
export const BASE = ORIGIN + PATH;
const APPVIEW = "https://public.api.bsky.app";
const ENTRYWAY = "https://bsky.social";
const MAX_BYTES = 512 * 1024;

export function normalizeHandle(input) {
  if (typeof input !== "string") return null;
  const handle = input.trim().replace(/^@/, "").toLowerCase();
  if (handle.length > 253 || handle === "handle.invalid" ||
      !/^(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z](?:[a-z0-9-]{0,61}[a-z0-9])?$/.test(handle)) return null;
  return handle;
}

export function suggestedHandle(handle) {
  const first = normalizeHandle(handle)?.split(".")[0];
  if (!first) return "";
  const name = first.replace(/-+/g, "_").slice(0, 16).replace(/_$/, "");
  return validateHandle(name) === "valid" ? name : "";
}

// A custom domain can resolve through the public AppView. Discovery never
// fetches the typed domain or an arbitrary PDS from the server.
export function allowedURL(input) {
  const url = new URL(input);
  return url.protocol === "https:" && !url.username && !url.password && !url.port &&
    ([APPVIEW, ENTRYWAY, "https://plc.directory", "https://at.aesthetic.computer"].includes(url.origin) ||
      url.hostname.endsWith(".host.bsky.network"));
}

export async function guardedFetch(input, init) {
  const request = new Request(input, init);
  if (!allowedURL(request.url)) throw Error("Unsupported identity server");
  const response = await fetch(request, {
    redirect: "error", signal: AbortSignal.any([request.signal, AbortSignal.timeout(8500)]),
  });
  if (Number(response.headers.get("content-length")) > MAX_BYTES) {
    await response.body?.cancel();
    throw Error("Identity response too large");
  }
  if (!response.body) return response;
  // Compressed and chunked responses can exceed their advertised size.
  let size = 0;
  return new Response(response.body.pipeThrough(new TransformStream({
    transform(chunk, controller) {
      size += chunk.byteLength;
      if (size > MAX_BYTES) throw Error("Identity response too large");
      controller.enqueue(chunk);
    },
  })), response);
}

export async function publicProfile(did, handle, request = guardedFetch) {
  const profile = { did, handle: normalizeHandle(handle) };
  try {
    const response = await request(APPVIEW + "/xrpc/app.bsky.actor.getProfile?actor=" + encodeURIComponent(did),
      { signal: AbortSignal.timeout(3500) });
    if (!response.ok) return profile;
    const data = await response.json();
    if (data.did !== did) return profile;
    if (typeof data.displayName === "string") {
      profile.displayName = Array.from(data.displayName.replace(/[\p{Cc}\p{Cf}]/gu, "").trim()).slice(0, 64).join("");
    }
    if (typeof data.avatar === "string" && data.avatar.length < 512) {
      const avatar = new URL(data.avatar);
      if (avatar.origin === "https://cdn.bsky.app" && !avatar.username && !avatar.password &&
          avatar.pathname.startsWith("/img/avatar/plain/" + did + "/")) profile.avatar = avatar.origin + avatar.pathname;
    }
  } catch { /* a missing public profile must not cost someone a login */ }
  return profile;
}

// Construct a fresh client per call. The pending SDK state (including PKCE
// and DPoP material) travels in the encrypted, single-use browser transaction.
// Session tokens never leave this invocation, even on concurrent sign-ins.
export async function createIdentity(privateKey, request = guardedFetch) {
  const key = createPrivateKey({ key: Buffer.from(privateKey, "base64"), type: "pkcs8", format: "der" });
  const jwk = key.export({ format: "jwk" });
  if (jwk.crv !== "P-256") throw Error("Expected a P-256 signing key");
  const kid = createHash("sha256").update(jwk.x + jwk.y).digest("base64url").slice(0, 16);
  const signingKey = await JoseKey.fromJWK({ ...jwk, alg: "ES256", kid });
  function client(holder = {}) {
    const sessions = new Map();
    return new NodeOAuthClient({
      clientMetadata: {
        client_id: BASE + "/client-metadata.json", client_uri: ORIGIN, client_name: "Aesthetic Computer",
        policy_uri: ORIGIN + "/privacy-policy.html", redirect_uris: [BASE + "/callback"],
        application_type: "web", response_types: ["code"], grant_types: ["authorization_code"],
        scope: "atproto", dpop_bound_access_tokens: true,
        token_endpoint_auth_method: "private_key_jwt", token_endpoint_auth_signing_alg: "ES256",
        jwks_uri: BASE + "/jwks.json",
      },
      keyset: [signingKey], requestLock: requestLocalLock,
      handleResolver: APPVIEW, fetch: request,
      stateStore: {
        async set(key, value) { holder.key = key; holder.value = value; },
        async get(key) { if (holder.key === key) return holder.value; },
        async del() { delete holder.value; },
      },
      sessionStore: {
        async set(key, value) { sessions.set(key, value); },
        async get(key) { return sessions.get(key); },
        async del(key) { sessions.delete(key); },
      },
    });
  }
  const { clientMetadata, jwks } = client();
  return {
    clientMetadata, jwks,
    async start(handle, state) {
      const pending = {};
      const sdk = client(pending);
      if (handle) {
        const verified = await sdk.identityResolver.resolve(handle);
        if (verified.handle !== handle) throw Error("Unverified handle");
        pending.did = verified.did;
      }
      const url = await sdk.authorize(pending.did || ENTRYWAY, { state, scope: "atproto" });
      if (!allowedURL(url) || ![ENTRYWAY, "https://at.aesthetic.computer"].includes(url.origin)) {
        throw Error("Unsupported authorization server");
      }
      return { url: url.href, pending };
    },
    async finish(params, pending, expected) {
      const sdk = client(pending);
      const { session, state } = await sdk.callback(params);
      try {
        if (state !== expected || (pending.did && session.did !== pending.did)) throw Error("Different identity");
        const identity = await sdk.identityResolver.resolve(session.did);
        if (identity.did !== session.did) throw Error("Invalid identity");
        return await publicProfile(session.did, identity.handle, request);
      } finally {
        // Identity only. Discard the in-memory store even when revocation fails.
        try { await sdk.revoke(session.did); } catch {}
      }
    },
  };
}
