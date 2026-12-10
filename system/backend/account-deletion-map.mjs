// What account deletion leaves alone, and why, 2026.12.09
// Every MongoDB collection the backend names is either written by the purge
// (account-deletion.mjs: DELETE and STEPS) or listed here with the reason the
// purge leaves it. system/tests/account-deletion-coverage.test.mjs scans the
// server code for collection names and fails on one that is in neither place,
// so a new kind of record cannot quietly outlive its account.

const ANON_35 = "anonymous: a random id, no account, email or IP; expires after 35 days";
const SOTCE = "Sotce Net, a separate Auth0 tenant with its own deletion (sotce-net.mjs, /delete-account)";
const ADMIN = "an admin tool's own records; they name only the admin who acted";

export const LEFT = {
  "ac-devices": "the AC Native laptop registry: hardware fingerprints and slot names, kept by admins",
  "aesel-installs": "installer step reports under a random run id, with no account, IP or host name; expire after 35 days",
  "app-opens": ANON_35,
  "blank-orders": "paid AC Blank hardware orders, kept for tax and delivery; keyed by the email typed at checkout",
  "bundle-telemetry": "boot beacons from packed bundles: an IP and browser string, but no account to find them by",
  "chat-codes": "short codes for chat messages; once a message is deleted its code points at nothing",
  "chat-sotce": SOTCE,
  "choir-posts-archive": "copies of expired curated choir listings, written by @choir, not by members",
  "choir-tags": "tag names and how often they are used; no one's name",
  "clairic-budget": "rate-limit counters under a hash of the sub; they expire within two days",
  device_auth: "AC Native device-login handoffs, not keyed by account; deleted on handover or after 10 minutes",
  downloads: "direct app downloads under a keyed hash of the IP, with no account",
  "easel-musical-jev-budget": "rate-limit counters under a hash of the sub; they expire within two days",
  "email-blast-history": "one summary per email blast: subject and counts, no addresses",
  "email-blast-unsubscribes": "the opt-out list, kept so an address that asked to stop is never mailed again",
  "false.work-builds": "False.Work game build catalog; no accounts",
  "false.work-plugins": "False.Work plugin release catalog; no accounts",
  "false.work-reports": "False.Work playtest reports under a typed tester name, not an AC account",
  "handle-holds": "a 10-minute hold on a handle during sign-up, under a random attempt id",
  "image-generation-budget": "AC's own monthly image spend; no accounts",
  "jas-stretched-paintings": "@jeffrey's catalog of his own paintings",
  "jas-tags": "@jeffrey's tags for his own paintings",
  "kidlisp-logs": "KidLisp runtime events with an IP and device string but no account; expire after 30 days",
  locations: "@jeffrey's own location points; nothing else writes here",
  "mail-events": "mail delivery events: a trace id and the address's shape, never the address; expire after 30 days",
  "menuband-downloads": "download counts per Menu Band version",
  "menuband-logs": "crash reports sent by hand, with no account to find them by",
  "metrics-daily": "daily totals; no one in them",
  "mime-engagement": "view counts under a random visit id",
  "mime-media-threads": "reply counts per media thread",
  "mood-codes": "short codes for moods; once a mood is deleted its code points at nothing",
  "native-app-sessions": ANON_35,
  "nelabel-drops": "NELA club sampler drops under a typed name, not an AC account",
  "network-recognition": ANON_35,
  "network-visits": ANON_35,
  "nopaint-classic-paintings": "No Paint classic paintings, made without an account",
  "nopaint-login-links": "pending email sign-in links under a hash of the email; expire after 10 minutes",
  "nopaint-teacher-notes": "letters sent through nopaint.art's teacher form, not tied to an account",
  "nopaint-trials": ANON_35,
  "nopaint-usage": ANON_35,
  "oauth-clients": "connector apps that registered themselves; no person",
  "oskiewar-footage": "drawn frames of a recorded round, under the round's id; the round loses the person's nameplate",
  "oskiewar-generation-budget": "daily photo counts under a salted pseudonym of the sub; expire after two days",
  "oskiewar-jev": "Jev budget counters per day and match; no accounts",
  "oskiewar-pop-days": "pop totals per day; no one in them",
  "oskiewar-pops": "dummy pops under a keyed hash of the IP; expire after 49 hours",
  "oskiewar-reel-insights": "AC's own Instagram reel numbers",
  "paper-hits": "paper PDF views with an IP and browser string but no account to find them by",
  "piece-hits": "hit totals per piece; a person's own visits are in piece-user-hits, which is purged",
  plugins: "Max for Live plugin releases",
  prompts: "typed prompts logged with no account, the hour rounded and email addresses taken out",
  secrets: "service credentials",
  sfx: "generated sound effects cached by their words; no account",
  sketches: "prompt words cached beside a KidLisp code; the KidLisp row carries the owner and is purged",
  "signup-attempts": ANON_35,
  "sotce-asks": SOTCE,
  "sotce-bans": "Sotce Net bans, kept so a ban outlives the account it was made for",
  "sotce-notification-choices": SOTCE,
  "sotce-page-photos": SOTCE,
  "sotce-pages": SOTCE,
  "sotce-requests": SOTCE,
  "sotce-touches": SOTCE,
  "spell-approvals": "@jeffrey's approvals of spells",
  tickets: "Botce visit tickets bought through Stripe, kept as purchase records; keyed by the receipt email",
  "voice-sample-hours": "the voice renderer's hourly quota",
  "voice-sample-leases": "the voice renderer's lock",
  "whistlegraph-curation": ADMIN,
  "whistlegraph-curation-audit": ADMIN,
  "whistlegraph-deployments": ADMIN,
  "whistlegraph-public-meta": "the whistlegraph.org archive's public index; no accounts",
  "whistlegraph-public-posts": "the whistlegraph.org archive's public index; no accounts",
  "whistlegraph-public-works": "the whistlegraph.org archive's public index; artist credits, not accounts",
  "whistlegraph-releases": "the TestFlight build record",
};

// Fields that may still name a deleted account, on purpose. The sweep
// reports them as kept, not as remnants, so the admins' report still shows
// them.
export const KEPT_FIELDS = {
  "email-blast-unsubscribes": { email: "an address that asked not to be mailed stays on the opt-out list" },
  "blank-orders": { "customer.email": "a paid hardware order keeps its receipt address for tax and delivery" },
  tickets: { email: "a paid ticket keeps its receipt address as a purchase record" },
  "nopaint-teacher-notes": { email: "a letter keeps the address it was sent from; delete it by hand if asked" },
};

// Rows that belong to the person's Sotce Net account. When both Auth0
// tenants gave a person the same sub, as one social sign-in can, these carry
// it, but Sotce Net's own deletion is what removes them.
const SOTCE_ROWS = {
  "account-activity": (row) => row.tenant === "sotce",
  hearts: (row) => row.type === "chat-sotce",
};
export function sotceRow(collection, row) {
  if (collection === "chat-sotce" || collection.startsWith("chat-sotce-")) return true;
  if (collection.startsWith("sotce-")) return true;
  return SOTCE_ROWS[collection]?.(row) === true;
}
