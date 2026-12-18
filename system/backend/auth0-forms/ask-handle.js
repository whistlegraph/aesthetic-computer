/**
 * ask-handle — a new account picks its @handle on the sign-in page.
 *
 * Auth0 post-login Action for the `aesthetic` tenant; see README.md here.
 * Bind it AFTER link-email-identity, so an emailed-code or social sign-in has
 * already been folded into the account it belongs to.
 *
 * It shows the "Pick your handle" Form when Aesthetic Computer says the
 * account has no handle, and only then. The Form's flow claims the name on
 * AC (POST /handle with the signup secret) and shows AC's own words when the
 * name is taken or won't do, so the rules live in one place: AC.
 *
 * `app_metadata.handle` is a note that the question was answered, so the
 * next login asks nothing. AC's `@handles` stays the truth.
 *
 * Ordinary sign-ins can fall back to asking in AC. Bluesky must establish
 * the correct primary account before issuing any tokens, even on retries.
 *
 * Secrets: SIGNUP_SECRET and BLUESKY_SECRET (derived by install.mjs), FORM_ID and optionally
 * ONLY_EMAILS — a regular expression; when set, only matching addresses are
 * asked. It is how the Action is tried on test accounts before everyone.
 */

const AC = "https://aesthetic.computer/handle";

async function bluesky(event, api) {
  const deny = () => api.access.deny("Couldn’t confirm your Bluesky connection. Please sign in again.");
  try {
    const { BLUESKY_SECRET, FORM_ID } = event.secrets;
    const identity = event.user.identities?.find(i => i.provider === "oauth2" && i.connection === "bluesky");
    if (!BLUESKY_SECRET || !FORM_ID || !identity) return deny();
    const response = await fetch("https://aesthetic.computer/api/bluesky-login/binding", {
      method: "POST", redirect: "error", signal: AbortSignal.timeout(10000),
      headers: { "content-type": "application/json", "x-ac-bluesky": BLUESKY_SECRET },
      body: JSON.stringify({ subject: event.user.user_id, identityId: identity.user_id }),
    });
    if (!response.ok) return deny();
    const { subject, handle, suggestion } = await response.json();
    if (typeof subject !== "string" || !subject || !(handle === null || typeof handle === "string")) return deny();
    api.idToken.setCustomClaim("https://aesthetic.computer/bluesky-login", true);
    if (subject !== event.user.user_id) {
      // Lith checked both identities and completed the Management API link.
      if (!handle || !event.user.user_id.startsWith("oauth2|bluesky|")) return deny();
      api.authentication.setPrimaryUser(subject);
      return;
    }
    if (handle || event.request?.query?.prompt === "none" || event.transaction?.protocol === "oauth2-refresh-token") return;
    api.prompt.render(FORM_ID, { fields: { handle: suggestion || "" }, vars: { email_status: "none" } });
  } catch { return deny(); }
}

exports.onExecutePostLogin = async (event, api) => {
  if (event.connection?.name === "bluesky" || event.user.user_id?.startsWith("oauth2|bluesky|")) {
    return bluesky(event, api);
  }
  try {
    if (event.user.app_metadata?.handle) return;
    const { SIGNUP_SECRET, FORM_ID, ONLY_EMAILS } = event.secrets;
    if (!SIGNUP_SECRET || !FORM_ID) return;
    if (ONLY_EMAILS && !new RegExp(ONLY_EMAILS, "i").test(event.user.email || "")) return;
    // A token exchange or a silent refresh has no page to show a form on.
    if (event.transaction?.protocol && !/^(oidc-basic-profile|oidc-implicit-profile|oidc-hybrid-profile|samlp|wsfed)$/.test(event.transaction.protocol)) return;
    if (event.request?.query?.prompt === "none") return;

    const response = await fetch(AC, {
      method: "POST",
      headers: { "content-type": "application/json", "x-ac-signup": SIGNUP_SECRET },
      body: JSON.stringify({ sub: event.user.user_id, email: event.user.email, email_verified: event.user.email_verified === true }),
      signal: AbortSignal.timeout(5000),
    });
    if (!response.ok) return;
    const known = await response.json();
    if (known.ok === "yes" && known.handle) { api.user.setAppMetadata("handle", known.handle); return; }
    if (known.ok !== "no") return;
    api.prompt.render(FORM_ID, { vars: { email_status: String(event.user.email_verified) } });
  } catch (error) {
    console.log("ask-handle: skipped —", error.message);
  }
};

exports.onContinuePostLogin = async (event, api) => {
  try {
    const handle = event.prompt?.fields?.handle;
    if (!handle) return;
    api.user.setAppMetadata("handle", String(handle).replace(/^@/, ""));
    // Only this login completed the hosted handle form. A login can turn
    // into a signup on the hosted page, regardless of the original hint.
    if (event.client?.client_id === "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt") {
      api.idToken.setCustomClaim("https://aesthetic.computer/handle-created", true);
    }
  } catch (error) {
    console.log("ask-handle: continue —", error.message);
  }
};
