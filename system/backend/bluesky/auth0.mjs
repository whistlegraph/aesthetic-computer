// The outer transaction belongs to Auth0. An existing account also needs a
// fresh sign-in of its own before it can add or remove a sign-in method.
import { createRemoteJWKSet, jwtVerify } from "jose";
import { BASE } from "./identity.mjs";
import { equal, random, sha, PROOF_MS } from "./storage.mjs";
import { isBlueskySubject, providerSub } from "./subjects.mjs";

export const SPA = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt";
export const AUTH = "https://hi.aesthetic.computer";
export const TENANT = "https://aesthetic.us.auth0.com";
export const CALLBACK = BASE + "/account-callback";
export const CLIENT = "ac-bluesky";
const ISSUER = AUTH + "/";
const jwks = createRemoteJWKSet(new URL(".well-known/jwks.json", ISSUER));
const identity = user => user.identities?.find(i => i.provider === "oauth2" && i.connection === "bluesky");
const matches = (id, value) => value === id || value === "bluesky|" + id;

export function authorization(query) {
  const redirect = query.get("redirect_uri");
  const challenge = query.get("code_challenge");
  const state = query.get("state");
  if (query.get("client_id") !== CLIENT || query.get("response_type") !== "code" ||
      ![AUTH + "/login/callback", TENANT + "/login/callback"].includes(redirect) ||
      query.get("scope") !== "profile" || !state || state.length > 2048 ||
      query.get("code_challenge_method") !== "S256" || !/^[A-Za-z0-9_-]{43}$/.test(challenge || "")) {
    throw Error("Invalid authorization request");
  }
  return { redirect, challenge, state };
}

export function startAccount() {
  const proof = { state: random(), nonce: random(), verifier: random() };
  const params = new URLSearchParams({
    client_id: SPA, redirect_uri: CALLBACK, response_type: "code", scope: "openid profile email",
    prompt: "login", max_age: "0", state: proof.state, nonce: proof.nonce,
    code_challenge: sha(proof.verifier), code_challenge_method: "S256",
  });
  return { proof, url: AUTH + "/authorize?" + params };
}

export async function finishAccount(query, proof, { request = fetch, keys = jwks, now = Date.now } = {}) {
  if (!equal(query.get("state"), proof.state) || !query.get("code") || query.has("error")) throw Error("Invalid sign-in");
  const response = await request(AUTH + "/oauth/token", {
    method: "POST", redirect: "error", signal: AbortSignal.timeout(8500),
    body: new URLSearchParams({ client_id: SPA, redirect_uri: CALLBACK, grant_type: "authorization_code",
      code_verifier: proof.verifier, code: query.get("code") }),
  });
  if (!response.ok) throw Error("Sign-in failed");
  const { id_token } = await response.json();
  const { payload } = await jwtVerify(id_token, keys, {
    issuer: ISSUER, audience: SPA, algorithms: ["RS256"], currentDate: new Date(now()),
    requiredClaims: ["nonce", "sub", "exp", "iat", "auth_time"],
  });
  const age = now() - 1000 * payload.auth_time;
  if (!equal(payload.nonce, proof.nonce) || !Number.isInteger(payload.auth_time) || age < -5000 || age >= PROOF_MS ||
      (payload.azp && payload.azp !== SPA) || (Array.isArray(payload.aud) && payload.aud.length > 1 && payload.azp !== SPA) ||
      !/^(?:auth0|google-oauth2|apple|email)\|[\w.-]+$/.test(payload.sub) || payload.email_verified !== true ||
      payload["https://aesthetic.computer/bluesky-login"] === true) throw Error("Use a verified AC sign-in");
  return { sub: payload.sub, authenticatedAt: payload.auth_time * 1000 };
}

export function accountManager({ managementToken, request = fetch }) {
  async function call(sub, method = "GET", path = "", data) {
    const result = await request(TENANT + "/api/v2/users/" + encodeURIComponent(sub) + path, {
      method, redirect: "error", signal: AbortSignal.timeout(5500),
      headers: { Authorization: "Bearer " + await managementToken(), "content-type": "application/json" },
      ...(data && { body: JSON.stringify(data) }),
    });
    if (!result.ok) throw Error("Account check failed");
    return result.status === 204 ? null : result.json();
  }
  async function verified(sub) {
    const user = await call(sub, "GET", "?fields=user_id,identities,blocked,email_verified");
    if (user.user_id !== sub || user.blocked || user.email_verified !== true || isBlueskySubject(sub)) {
      throw Error("Inactive primary account");
    }
    return user;
  }
  return {
    async check(sub) { await verified(sub); },
    // Invoked only by the post-login Action after the profile exchange.
    // Both the random secondary id and its one allowed owner come from AC.
    async bind(link, subject, identityId) {
      if (!matches(link._id, identityId)) throw Error("Identity mismatch");
      const secondary = providerSub(link._id);
      if (link.sub === secondary && subject === secondary) return;
      if (subject !== secondary && subject !== link.sub) throw Error("Wrong account");
      const account = await verified(link.sub);
      const current = identity(account);
      if (current) {
        if (!matches(link._id, current.user_id)) throw Error("Account already linked");
        return;
      }
      if (subject !== secondary) throw Error("Missing social identity");
      const user = await call(secondary, "GET", "?fields=user_id,identities,blocked");
      if (user.blocked || user.user_id !== secondary || user.identities?.length !== 1 ||
          identity(user)?.user_id !== identityId) throw Error("Wrong secondary identity");
      const identities = await call(link.sub, "POST", "/identities", { provider: "oauth2", user_id: identityId });
      if (!matches(link._id, identity({ identities })?.user_id)) throw Error("Could not verify link");
    },
    async disconnect(link) {
      const other = identity(await verified(link.sub));
      if (!other) return; // confirmed locally, but never used for a login
      if (!matches(link._id, other.user_id)) throw Error("Identity mismatch");
      await call(link.sub, "DELETE", "/identities/oauth2/" + encodeURIComponent(other.user_id));
    },
  };
}
