#!/usr/bin/env node
// cf-cache-rules.mjs — make sure Cloudflare caches rax's stamped modules.
//
// Usage:
//   node lith/scripts/cf-cache-rules.mjs          # add or repair the rules
//   node lith/scripts/cf-cache-rules.mjs --check  # report only, change nothing
//
// rax asks for its modules by stamp (`/rax/view.mjs?v=mxa1bbzseef0`). For the
// current stamp its server answers `public, max-age=31536000, immutable`; for
// no stamp or an old one it answers `no-store`. The zone's older catch-all rule
// ("Cache static assets") caches every .mjs for one hour whatever the origin
// says, so stamped modules fell out of the edge after an hour and unstamped
// ones were kept for an hour against the origin's no-store.
//
// This adds two rules after the catch-all. Later cache rules win, so for
// /rax/ and /dool/ modules on aesthetic.computer:
//   1. stamped (a non-empty `v`): cache, and keep it as long as the origin says.
//   2. not stamped: never cache.
// The query string stays in the cache key (Cloudflare's default), so a new
// stamp is a new address. The page, the APIs, the sockets and the streams are
// not .mjs and so are not touched. Other rules in the zone are left exactly as
// they are: rules are added and patched one at a time, never put as a set.
//
// Credentials come from the vault through toolchain/domains/cloudflare.mjs.

import { zone, phaseRuleset, createPhaseRuleset, addRule, updateRule }
  from "../../toolchain/domains/cloudflare.mjs";

const HOST = "aesthetic.computer";
const PHASE = "http_request_cache_settings";
const check = process.argv.includes("--check");

const raxModule = `(http.host eq "${HOST}"` +
  ` and (starts_with(http.request.uri.path, "/rax/") or starts_with(http.request.uri.path, "/dool/"))` +
  ` and http.request.uri.path.extension eq "mjs")`;
const stamped = `(http.request.uri.args["v"][0] ne "")`;

// `ref` is our handle on each rule, so a rerun finds it again.
const WANT = [
  {
    ref: "rax_stamped_modules",
    description: "rax: stamped modules (?v=) are cached as long as the origin says (immutable, 1 year)",
    expression: `${raxModule} and ${stamped}`,
    action: "set_cache_settings",
    action_parameters: {
      cache: true,
      edge_ttl: { mode: "respect_origin" },
      browser_ttl: { mode: "respect_origin" },
    },
    enabled: true,
  },
  {
    ref: "rax_unstamped_modules",
    description: "rax: modules without a stamp are never cached (the origin says no-store)",
    expression: `${raxModule} and not ${stamped}`,
    action: "set_cache_settings",
    action_parameters: { cache: false },
    enabled: true,
  },
];

// Cloudflare hands keys back in its own order, so compare with keys sorted.
const sorted = (value) => value && typeof value === "object" && !Array.isArray(value)
  ? Object.fromEntries(Object.keys(value).sort().map((key) => [key, sorted(value[key])]))
  : value;
const same = (have, want) =>
  have.expression === want.expression &&
  have.action === want.action &&
  have.description === want.description &&
  have.enabled === want.enabled &&
  JSON.stringify(sorted(have.action_parameters)) === JSON.stringify(sorted(want.action_parameters));

const z = await zone(HOST);
if (!z) throw new Error(`no Cloudflare zone for ${HOST}`);
let ruleset = await phaseRuleset(z.id, PHASE);

if (!ruleset) {
  console.log(`${HOST}: no cache rules yet`);
  if (check) process.exit(1);
  ruleset = await createPhaseRuleset(z.id, PHASE, "Cache rules", WANT);
  console.log(`made the ruleset with ${WANT.length} rules`);
} else {
  let drift = false;
  for (const want of WANT) {
    const have = ruleset.rules.find((rule) => rule.ref === want.ref);
    if (have && same(have, want)) { console.log(`ok       ${want.ref}`); continue; }
    drift = true;
    if (check) { console.log(`${have ? "differs" : "missing"}  ${want.ref}`); continue; }
    ruleset = have
      ? await updateRule(z.id, ruleset.id, have.id, want)
      : await addRule(z.id, ruleset.id, want);
    console.log(`${have ? "updated" : "added"}  ${want.ref}`);
  }
  if (check && drift) process.exit(1);
}

// Ours must come after every rule that is not ours, or the catch-all wins.
const refs = new Set(WANT.map((w) => w.ref));
const order = ruleset.rules.map((rule) => (refs.has(rule.ref) ? "ours" : "other"));
if (order.lastIndexOf("other") > order.indexOf("ours")) {
  console.log(`warning: a rule that is not ours comes after ours: ${order.join(", ")}`);
  process.exit(1);
}
console.log(`${HOST} ${PHASE}: ${ruleset.rules.length} rules, ours last`);
