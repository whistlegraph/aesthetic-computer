// Hosted sign-in for AC and rax.ac. Keep the ordinary login and the rest of
// the API independent of this optional connection, including at Lith startup.
import { connect } from "../../backend/database.mjs";
import { handleFor, getAccessToken } from "../../backend/authorization.mjs";
import { accountLocked } from "../../backend/account-lock.mjs";
import { handleQuarantined } from "../../backend/account-deletion.mjs";
import { handleStatus } from "../../backend/handle-hold.mjs";
import { filter } from "../../backend/filter.mjs";
import { validateHandle } from "../../public/aesthetic.computer/lib/text.mjs";
import { createLogin, json, unavailable } from "../../backend/bluesky/login.mjs";
import { createIdentity, PATH } from "../../backend/bluesky/identity.mjs";
import { storage } from "../../backend/bluesky/storage.mjs";
import { accountManager } from "../../backend/bluesky/auth0.mjs";

let ready;
async function setup() {
  const root = process.env.AUTH0_M2M_SECRET;
  const identity = await createIdentity(process.env.AC_BLUESKY_PRIVATE_KEY);
  const { db } = await connect();
  const store = await storage(db, root);
  const accounts = accountManager({ managementToken: async () => getAccessToken((await import("got")).got) });
  const available = async name => {
    const check = await handleStatus(db, name, null, { validateHandle, filter, handleQuarantined });
    return check.status === "free";
  };
  return createLogin({ root, identity, store, accounts, accountLocked, handleFor, available });
}

export async function handler(event) {
  const status = event.path === PATH + "/status" && event.httpMethod === "GET";
  const manage = event.path === PATH + "/manage" && event.httpMethod === "GET";
  // Stage the public metadata before exposing the optional in-page button.
  const mode = process.env.AC_BLUESKY_LOGIN;
  if (event.headers?.host !== "aesthetic.computer") return json(404, { error: "unavailable" });
  if (!["1", "preview"].includes(mode)) {
    if (manage) return unavailable();
    return status ? json(200, { enabled: false }) : json(404, { error: "unavailable" });
  }
  try {
    const login = await (ready ||= setup());
    if (status) return json(200, { enabled: mode === "1" });
    return await login(event);
  } catch {
    ready = undefined;
    return manage ? unavailable() : json(503, { error: "unavailable" });
  }
}
