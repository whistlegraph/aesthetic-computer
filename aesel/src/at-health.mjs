import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { hosted } from "./libaesel.mjs";

const git = promisify(execFile);
const pds = "https://at.aesthetic.computer/xrpc/";
const knot = "https://knot.aesthetic.computer";
async function xrpc(url) {
  const response = await fetch(url, { signal: AbortSignal.timeout(12000) });
  return { status: response.status, body: await response.json().catch(() => ({})) };
}

const probes = {
  async pds() {
    const { status, body } = await xrpc(pds + "_health");
    const migration = body.spacesMigration;
    const ok = status === 200 && typeof body.version === "string" && migration?.failing === 0 &&
      migration.sweepFailing === 0 && migration.unpublishable === 0;
    const counts = Object.fromEntries(["total", "storesMigrated", "keysPublished", "unpublishable",
      "deactivated", "failing", "sweepFailing"].filter((key) => Number.isInteger(migration?.[key]))
      .map((key) => [key, migration[key]]));
    return { ok, status, version: body.version, migration: counts };
  },
  async publicRepos() {
    const { status, body } = await xrpc(pds + "com.atproto.sync.listRepos?limit=1");
    return { ok: status === 200 && Boolean(body.repos?.[0]?.did), status };
  },
  async spacesApi() {
    const { status, body } = await xrpc(pds + "com.atproto.space.listSpaces");
    return { ok: status === 401 && body.error === "AuthMissing", status };
  },
  async aestheticSpace() {
    const { checkPolicy } = await import("../../at/login-prototype/space-client.mjs");
    return checkPolicy();
  },
  async knot() {
    let response = await xrpc(knot + "/xrpc/org.tangled.knot.describeKnot");
    if (response.status === 404) {
      response = await xrpc(knot + "/xrpc/sh.tangled.knot.version");
      return { ok: response.status === 200 && Boolean(response.body.version), api: "legacy", version: response.body.version };
    }
    return { ok: response.status === 200 && response.body.did === "did:web:knot.aesthetic.computer" &&
      Boolean(response.body.version), api: "current", version: response.body.version };
  },
  async gitMain() {
    const { stdout } = await git("git", ["ls-remote", "--exit-code", knot + "/aesthetic.computer/core", "refs/heads/main"],
      { timeout: 20000, env: { ...process.env, GIT_TERMINAL_PROMPT: "0" } });
    return { ok: /^[0-9a-f]{40,64}\s+refs\/heads\/main\s*$/.test(stdout) };
  },
};

export async function runAtHealth({ task, auth, onEvent }) {
  const evidence = Object.fromEntries(await Promise.all(Object.entries(probes).map(async ([name, probe]) => {
    try { return [name, await probe()]; }
    catch { return [name, { ok: false, error: "Probe failed or timed out" }]; }
  })));
  onEvent({ turn: 1, method: "at/health", params: evidence });
  const { text, usage } = await hosted(auth, { client: "aesel-at-health" }).infer({
    model: task.model, max_tokens: 1024, reasoning: { effort: "none" },
    system: "Interpret these public service probes for the AC operator in at most 45 words. Flag failed probes, migration lag and the legacy Knot API. A 401 in spacesApi confirms only that authentication is enforced. aestheticSpace reports the owner-authenticated policy check, or its pending state. Git push was not tested. Use only observed evidence.",
    messages: [{ role: "user", content: JSON.stringify(evidence) }],
  });
  if (!text.trim()) throw Error("Aesel returned an empty health assessment");
  onEvent({ turn: 1, method: "turn/usage", params: { usage } });
  const failed = Object.keys(evidence).filter((name) => evidence[name].ok === false);
  const delivered = failed.length === 0;
  const acceptance = evidence.aestheticSpace.ok === null ? "service probes passed, Space policy pending" : "service probes passed";
  return { delivered, reviewed: null, turns: [{ turn: 1, delivered, acceptance,
    error: failed.join(", "), notes: [text.trim()], evidence }] };
}
