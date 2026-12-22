#!/usr/bin/env node
// cf-cache-rules.mjs — Cloudflare rules for public runtime modules.
//
// Usage:
//   node lith/scripts/cf-cache-rules.mjs          # add or repair the rules
//   node lith/scripts/cf-cache-rules.mjs --check  # report only, change nothing
//   node lith/scripts/cf-cache-rules.mjs --zone laklok.com --check
//   node lith/scripts/cf-cache-rules.mjs --zone laklok.com  # only the clock room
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
// rax.ac is the same process at the root of its own name (`/view.mjs?v=…`,
// and p2, p3, p4.rax.ac for the views of a split screen). Its zone had none of
// these rules, so every module of every visit went to the origin: 302 requests,
// none answered at the edge (2026-12-19). The same two rules go there, by host
// alone, since the whole name is rax.
//
// Credentials come from the vault through toolchain/domains/cloudflare.mjs.

import { zone, phaseRuleset, createPhaseRuleset, addRule, updateRule }
  from "../../toolchain/domains/cloudflare.mjs";
import { parseArgs } from "node:util";

const PHASE = "http_request_cache_settings";
const { values: { check, zone: selected } } = parseArgs({
  options: { check: { type: "boolean" }, zone: { type: "string" } },
});

const stamped = `(http.request.uri.args["v"][0] ne "")`;

// `ref` is our handle on each rule, so a rerun finds it again.
const rules = (module) => [
  {
    ref: "rax_stamped_modules",
    description: "rax: stamped modules (?v=) are cached as long as the origin says (immutable, 1 year)",
    expression: `${module} and ${stamped}`,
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
    expression: `${module} and not ${stamped}`,
    action: "set_cache_settings",
    action_parameters: { cache: false },
    enabled: true,
  },
];

const ZONES = [
  {
    host: "aesthetic.computer",
    want: rules(`(http.host eq "aesthetic.computer"` +
      ` and (starts_with(http.request.uri.path, "/rax/") or starts_with(http.request.uri.path, "/dool/"))` +
      ` and http.request.uri.path.extension eq "mjs")`),
  },
  {
    host: "rax.ac",
    want: rules(`(http.host in {"rax.ac" "p2.rax.ac" "p3.rax.ac" "p4.rax.ac"}` +
      ` and http.request.uri.path.extension eq "mjs")`),
  },
  {
    host: "laklok.com",
    // This zone is opt-in. Caddy serves these public files directly. Keep
    // the short TTL on mutable modules and the long one on hashed workers.
    // The shell, piece sources, private data and API paths stay out.
    want: [{
      ref: "laklok_public_runtime",
      description: "Lær Klokken public modules follow the origin cache policy",
      expression: [
        '(http.host in {"laklok.com" "www.laklok.com"}',
        'and http.request.method in {"GET" "HEAD"}',
        'and http.request.uri.path.extension eq "mjs"',
        'and (http.request.uri.query eq "" or (starts_with(http.request.uri.query, "v=") and not (http.request.uri.query contains "&")))',
        'and (http.request.uri.path in {"/aesthetic.computer/boot.mjs" "/aesthetic.computer/bios.mjs"}',
        'or starts_with(http.request.uri.path, "/aesthetic.computer/lib/")',
        'or starts_with(http.request.uri.path, "/aesthetic.computer/dep/")',
        'or starts_with(http.request.uri.path, "/aesthetic.computer/disks/common/")))',
      ].join(" "),
      action: "set_cache_settings",
      action_parameters: {
        cache: true,
        edge_ttl: { mode: "respect_origin" },
        browser_ttl: { mode: "respect_origin" },
      },
      enabled: true,
    }],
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

let failed = false;
// Preserve the original, Rax-only scope of unqualified invocations.
const targets = ZONES.filter(({ host }) => selected === undefined ? host !== "laklok.com" : host === selected);
if (!targets.length) throw new Error(`unknown zone: ${selected}`);
for (const { host, want } of targets) {
  const z = await zone(host);
  if (!z) throw new Error(`no Cloudflare zone for ${host}`);
  let ruleset = await phaseRuleset(z.id, PHASE);

  if (!ruleset) {
    console.log(`${host}: no cache rules yet`);
    if (check) { failed = true; continue; }
    ruleset = await createPhaseRuleset(z.id, PHASE, "Cache rules", want);
    console.log(`made the ruleset with ${want.length} rules`);
  } else {
    for (const rule of want) {
      const have = ruleset.rules.find((r) => r.ref === rule.ref);
      if (have && same(have, rule)) { console.log(`ok       ${host} ${rule.ref}`); continue; }
      if (check) { failed = true; console.log(`${have ? "differs" : "missing"}  ${host} ${rule.ref}`); continue; }
      ruleset = have
        ? await updateRule(z.id, ruleset.id, have.id, rule)
        : await addRule(z.id, ruleset.id, rule);
      console.log(`${have ? "updated" : "added"}  ${host} ${rule.ref}`);
    }
  }

  // Ours must come after every rule that is not ours, or the catch-all wins.
  const refs = new Set(want.map((w) => w.ref));
  const order = ruleset.rules.map((rule) => (refs.has(rule.ref) ? "ours" : "other"));
  if (order.lastIndexOf("other") > order.indexOf("ours") && order.includes("ours")) {
    console.log(`warning: ${host}: a rule that is not ours comes after ours: ${order.join(", ")}`);
    failed = true;
    continue;
  }
  console.log(`${host} ${PHASE}: ${ruleset.rules.length} rules${order.includes("ours") ? ", ours last" : ""}`);
}
if (failed) process.exit(1);
